;;; Writer: AST -> TeX, and the .eikon page boundary.
;;;
;;; The AST writer is intentionally trivial.  A block's RAW is the only thing
;;; that goes back out; semantic slots never participate.  That is what makes
;;; “import, look, export” byte-exact even for constructs this package does not
;;; understand.
(cl:in-package #:eikonal.latex)

;;; ---------------------------------------------------------------------------
;;; Conditions
;;; ---------------------------------------------------------------------------

(define-condition latex-export-error (error)
  ((element :initarg :element :reader latex-export-error-element)
   (message :initarg :message :initform "无法把这个页面元素写成 LaTeX。"
            :reader latex-export-error-message))
  (:report (lambda (condition stream)
             (format stream "~a ~s"
                     (latex-export-error-message condition)
                     (latex-export-error-element condition)))))

(define-condition latex-bibliography-unavailable (error)
  ((reason :initarg :reason :reader latex-bibliography-unavailable-reason))
  (:report (lambda (condition stream)
             (format stream "还不能生成 .bbl：~a"
                     (latex-bibliography-unavailable-reason condition)))))

(define-condition latex-bibliography-error (error)
  ((message :initarg :message :initform "生成 .bbl 失败。"
            :reader latex-bibliography-error-message)
   (keys :initarg :keys :initform nil :reader latex-bibliography-error-keys)
   (resources :initarg :resources :initform nil
              :reader latex-bibliography-error-resources))
  (:report (lambda (condition stream)
             (format stream "~a~@[ 缺失 key：~{~a~^, ~}~]~@[ 资源：~{~a~^, ~}~]"
                     (latex-bibliography-error-message condition)
                     (latex-bibliography-error-keys condition)
                     (latex-bibliography-error-resources condition)))))

;;; ---------------------------------------------------------------------------
;;; AST -> source
;;; ---------------------------------------------------------------------------

(defun tex-block->source (block)
  "The block's exact source.  Signals when a block has no RAW."
  (let ((raw (tex-block-raw block)))
    (unless (stringp raw)
      (error "这个 tex-block 没有 raw 源，第一版不能写出：~s" block))
    raw))

(defun tex-document->source (document)
  "Reassemble a document: PREAMBLE + block RAWs + TAIL.

This is the lossless direction.  It does not pretty-print, reindent or
normalize anything beyond the LF normalization done by the reader."
  (with-output-to-string (out)
    (write-string (tex-document-preamble document) out)
    (dolist (block (tex-document-body document))
      (write-string (tex-block->source block) out))
    (write-string (tex-document-tail document) out)))

;;; ---------------------------------------------------------------------------
;;; Page elements
;;; ---------------------------------------------------------------------------

(defgeneric eikon-page-elements (page)
  (:documentation "A page or element list as a list of .eikon elements."))

(defmethod eikon-page-elements ((page eikonal.page:document))
  (base:document-elements page))

(defmethod eikon-page-elements ((page list))
  page)

(defmethod eikon-page-elements ((page t))
  (error 'latex-export-error
         :element page
         :message "这不是一个页面（也不是元素列表）："))

;;; ---------------------------------------------------------------------------
;;; Import / export between paths
;;; ---------------------------------------------------------------------------

(defun default-eikon-path (tex-path)
  "TeX 导入的默认页面后缀：`.eikon`（新格式；不再默认写旧 `.eikon`）。"
  (make-pathname :type "eikon" :defaults (pathname tex-path)))

(defun default-tex-path (eikon-path)
  (make-pathname :type "tex" :defaults (pathname eikon-path)))

(defun %eikon-page->document (page path)
  "PAGE (a page document or an eikon document) as an eikonal document."
  (if (typep page 'eikonal.page:document)
      (eikonal.eikon:eikon-document-from-page page :path path)
      page))

(defun write-eikon-file (page path &key (system "eikonal.latex"))
  "Write the semantic PAGE as a `.eikon` page at PATH.

SYSTEM is accepted for old callers; the page writer derives :requires from the
elements themselves."
  (declare (ignore system))
  (let* ((path (uiop:ensure-absolute-pathname (pathname path) (uiop:getcwd)))
         (document (%eikon-page->document page path)))
    (ensure-directories-exist path)
    (eikonal.eikon:eikon-document-save document path)
    path))

(defun eikon-page->stream (page stream &key (system "eikonal.latex"))
  "Write the semantic PAGE to STREAM in the PF1 `.eikon` format."
  (declare (ignore system))
  (let ((document (%eikon-page->document page nil)))
    (eikonal.eikon:write-eikon-document-to-stream document stream))
  stream)

(defun read-eikon-file (path)
  "Load PATH as an eikonal document (cross-references relinked)."
  (eikonal.eikon:eikon-document-load
   (uiop:ensure-absolute-pathname (pathname path) (uiop:getcwd))))

(defun %tex-export-path (path)
  "Return PATH with type .tex when it has no explicit type."
  (if (or (null (pathname-type path))
          (string-equal (pathname-type path) "tex"))
      (make-pathname :type "tex" :defaults path)
      path))

(defun tex-file->eikon-file (tex-path &optional eikon-path)
  "Import TEX-PATH into a semantic `.eikon` page, by default next to it.
Return (values EIKON-PATH DIAGNOSTICS)."
  (let* ((tex-path (uiop:ensure-absolute-pathname (pathname tex-path)
                                                  (uiop:getcwd)))
         (eikon-path (uiop:ensure-absolute-pathname
                    (or eikon-path (default-eikon-path tex-path)) (uiop:getcwd)))
         (document (read-tex-file tex-path)))
    (multiple-value-bind (page diagnostics)
        (tex-document->eikon-page
         document
         :base-directory (uiop:pathname-directory-pathname tex-path)
         :eikon-path eikon-path)
      (write-eikon-file page eikon-path)
      (values eikon-path diagnostics))))

(defun eikon-file->tex-file (eikon-path &optional tex-path)
  "Export EIKON-PATH to a .tex file using the core structured exporter.

This is the .tex-only library entry point; it returns the path of the main
.tex file that the exporter wrote."
  (let* ((eikon-path (uiop:ensure-absolute-pathname (pathname eikon-path)
                                                  (uiop:getcwd)))
         (tex-path (uiop:ensure-absolute-pathname
                    (%tex-export-path (or tex-path (default-tex-path eikon-path)))
                    (uiop:getcwd)))
         (directory (uiop:pathname-directory-pathname tex-path))
         (basename (or (pathname-name tex-path) "export"))
         (document (read-eikon-file eikon-path)))
    (ensure-directories-exist tex-path)
    (eikonal.eikon:eikon-export-latex document directory :basename basename)
    (merge-pathnames (format nil "~a.tex" basename) directory)))

;;; ---------------------------------------------------------------------------
;;; Citations and bibliography (LaTeX syntax only)
;;; ---------------------------------------------------------------------------

(defparameter *citation-commands*
  '("cite" "citep" "citet" "citealp" "citeauthor" "citeyear" "citeyearpar"
    "nocite" "autocite" "parencite" "textcite" "footcite" "supercite"
    "smartcite" "fullcite")
  "Citation commands recognized by the LaTeX package.  The entries themselves
come from eikonal.ebib when it is available; this list only finds syntax.")

(defun latex-command-name-at (source position)
  (when (and (< position (length source))
             (char= (char source position) #\\))
    (let ((index (1+ position)))
      (when (and (< index (length source))
                 (or (alpha-char-p (char source index))
                     (char= (char source index) #\@)))
        (let ((start index))
          (loop while (and (< index (length source))
                           (or (alpha-char-p (char source index))
                               (char= (char source index) #\@)))
                do (incf index))
          (values (string-downcase (subseq source start index)) index))))))

(defun latex-skip-spaces (source position)
  (loop while (and (< position (length source))
                   (member (char source position) '(#\Space #\Tab #\Newline)
                           :test #'char=))
        do (incf position))
  position)

(defun latex-skip-optional-brackets (source position)
  "Skip spaces and one [...] group at POSITION.  Return the position after it."
  (let ((position (latex-skip-spaces source position)))
    (if (and (< position (length source))
             (char= (char source position) #\[))
        (let ((close (position #\] source :start (1+ position))))
          (if close (1+ close) position))
        position)))

(defun citation-at (source position)
  "If a citation command starts at POSITION, return a plist describing it."
  (multiple-value-bind (name after) (latex-command-name-at source position)
    (when (and name (member name *citation-commands* :test #'equal))
      (let ((index (latex-skip-spaces source after))
            (optional '())
            (raw-start position))
        ;; optional arguments: [pre][post]
        (loop repeat 2
              do (when (and (< index (length source))
                            (char= (char source index) #\[))
                   (let ((close (position #\] source :start (1+ index))))
                     (when close
                       (push (subseq source (1+ index) close) optional)
                       (setf index (latex-skip-spaces source (1+ close)))))))
        (when (and (< index (length source))
                   (char= (char source index) #\{))
          (let ((close (position #\} source :start (1+ index))))
            (when close
              (let ((keys (split-comma-list (subseq source (1+ index) close))))
                (list :command name
                      :keys keys
                      :optional (nreverse optional)
                      :raw (subseq source raw-start (1+ close))
                      :start raw-start
                      :end (1+ close))))))))))

(defun latex-citations (document-or-source)
  "Find citation syntax in a TEX-DOCUMENT or a source string.
Returns plists (:COMMAND :KEYS :OPTIONAL :RAW :START :END)."
  (let* ((source (etypecase document-or-source
                   (tex-document
                    (with-output-to-string (out)
                      ;; Citations belong to the body; preamble macro
                      ;; definitions, the tail and verbatim blocks are not
                      ;; reference sites.
                      (dolist (block (tex-document-body document-or-source))
                        (unless (tex-block-verbatim-p block)
                          (write-string (tex-block-raw block) out)))))
                   (string document-or-source)))
         (citations '())
         (index 0))
    (loop while (< index (length source))
          do (let ((character (char source index)))
               (cond ((char= character #\%)
                      (setf index (or (position #\Newline source :start index)
                                      (length source))))
                     ((and (char= character #\\)
                           (< (1+ index) (length source))
                           (char= (char source (1+ index)) #\\))
                      (incf index 2))
                     ((char= character #\\)
                      (let ((verb-end (physics-skip-verb-at source index)))
                        (if verb-end
                            (setf index (min verb-end (length source)))
                            (let ((citation (citation-at source index)))
                              (if citation
                                  (progn
                                    (push citation citations)
                                    (setf index (getf citation :end)))
                                  (incf index))))))
                     (t (incf index)))))
    (nreverse citations)))

(defun latex-command-scan-text (document)
  "Preamble plus non-verbatim body: where declaration/citation commands live.

\\bibliographystyle and \\bibliography are legal in the body, so scanning only
the preamble misses normal documents.  Verbatim blocks are excluded."
  (with-output-to-string (out)
    (write-string (tex-document-preamble document) out)
    (dolist (block (tex-document-body document))
      (unless (tex-block-verbatim-p block)
        (write-string (tex-block-raw block) out)))))

(defun latex-bibliography-resources (document)
  "The \\bibliography / \\addbibresource names declared in DOCUMENT."
  (let* ((source (latex-command-scan-text document))
         (resources '())
         (index 0))
    (loop while (< index (length source))
          do (cond
               ((char= (char source index) #\%)
                (setf index (or (position #\Newline source :start index)
                                (length source))))
               ((and (< (1+ index) (length source))
                     (char= (char source index) #\\)
                     (char= (char source (1+ index)) #\\))
                (incf index 2))
               (t
                (let ((verb-end (physics-skip-verb-at source index)))
                  (if verb-end
                      (setf index (min verb-end (length source)))
                      (multiple-value-bind (name after)
                          (latex-command-name-at source index)
                        (cond
                          ((and name (string= name "bibliography"))
                  (let ((cursor (latex-skip-optional-brackets source after)))
                    (when (and (< cursor (length source))
                               (char= (char source cursor) #\{))
                      (let ((close (position #\} source :start (1+ cursor))))
                        (when close
                          (dolist (one (split-comma-list
                                        (subseq source (1+ cursor) close)))
                            (pushnew one resources :test #'equal))
                          (setf index (1+ close)))))))
                 ((and name (string= name "addbibresource"))
                  (let ((cursor (latex-skip-optional-brackets source after)))
                    (when (and (< cursor (length source))
                               (char= (char source cursor) #\{))
                      (let ((close (position #\} source :start (1+ cursor))))
                        (when close
                          (pushnew (string-trim '(#\Space #\Tab #\Newline)
                                                (subseq source (1+ cursor) close))
                                   resources :test #'equal)
                          (setf index (1+ close)))))))
                          (t (incf index)))))))))
    (nreverse resources)))

(defvar *latex-bbl-writer* nil
  "Optional override for the .bbl backend.

The default backend uses eikonal.ebib (see LATEX-BIBLIOGRAPHY.LISP).  A function
here receives (RESOURCES CITATIONS STREAM) and takes over; this is the escape
hatch for another bibliography system.")

(defun register-latex-bbl-writer (function)
  "Register FUNCTION as the .bbl backend, or NIL to remove it.
FUNCTION receives (RESOURCES CITATIONS STREAM); see *LATEX-BBL-WRITER*."
  (setf *latex-bbl-writer* function))

(defun latex-bbl-writer ()
  "The currently registered .bbl backend, or NIL."
  *latex-bbl-writer*)
