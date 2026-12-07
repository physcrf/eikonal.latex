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

(defgeneric eik-page-elements (page)
  (:documentation "A page or element list as a list of .eikon elements."))

(defmethod eik-page-elements ((page eikonal.page:document))
  (base:document-elements page))

(defmethod eik-page-elements ((page list))
  page)

(defmethod eik-page-elements ((page t))
  (error 'latex-export-error
         :element page
         :message "这不是一个页面（也不是元素列表）："))

(defgeneric eik-element->source (element &key ignore-unknown)
  (:documentation "One .eikon element as LaTeX source text."))

(defmethod eik-element->source ((element string) &key ignore-unknown)
  (declare (ignore ignore-unknown))
  element)

(defmethod eik-element->source ((element (eql :line)) &key ignore-unknown)
  (declare (ignore ignore-unknown))
  (string #\Newline))

(defmethod eik-element->source ((element tex-block) &key ignore-unknown)
  (declare (ignore ignore-unknown))
  (tex-block->source element))

(defmethod eik-element->source (element &key ignore-unknown)
  (if ignore-unknown
      ""
      (error 'latex-export-error
             :element element
             :message "页面里有无法写成 LaTeX 的元素：")))

(defun eik-page->tex-source (page &key ignore-unknown)
  "Turn a .eikon page (or an element list) back into LaTeX source.

Strings are written as-is, :LINE becomes a newline, and TEX-BLOCK objects write
their RAW source.  Unless IGNORE-UNKNOWN is true, any other element signals
LATEX-EXPORT-ERROR naming the object."
  (with-output-to-string (out)
    (dolist (element (eik-page-elements page))
      (write-string (eik-element->source element :ignore-unknown ignore-unknown)
                    out))))

;;; ---------------------------------------------------------------------------
;;; Import / export between paths
;;; ---------------------------------------------------------------------------

(defun default-eik-path (tex-path)
  "TeX 导入的默认页面后缀：`.eikon`（新格式；不再默认写旧 `.eikon`）。"
  (make-pathname :type "eikon" :defaults (pathname tex-path)))

(defun default-tex-path (eik-path)
  (make-pathname :type "tex" :defaults (pathname eik-path)))

(defun write-eik-file (page path &key (system "eikonal.latex"))
  "Write PAGE as a runnable .eikon page at PATH.

The file starts with the standard eikonal v3 header, then loads this package so
the constructor names in the page resolve, then writes the page form itself.
Only open trusted documents."
  (let* ((path (merge-pathnames (pathname path) (uiop:getcwd)))
         (temporary (merge-pathnames
                     (format nil ".~a.eikon-~d-~d.tmp"
                             (or (pathname-name path) "page")
                             (get-universal-time)
                             (random 1000000))
                     (uiop:pathname-directory-pathname path)))
         (elements (eik-page-elements page)))
    (ensure-directories-exist path)
    (handler-case
        (progn
          (with-open-file (out temporary :direction :output
                                         :if-exists :supersede
                                         :if-does-not-exist :create
                                         :external-format :utf-8)
            (eik-page->stream elements out :system system))
          (uiop:rename-file-overwriting-target temporary path))
      (error (condition)
        (ignore-errors (delete-file temporary))
        (error condition)))
    path))

(defun eik-page->stream (page stream &key (system "eikonal.latex"))
  "Write PAGE to STREAM as a PF1 `.eikon` page: preamble + document + pagedata.

The four-section format replaced the old `;;;` header in PF1 (2026-12-07);
`eikonal.page:write-page-header` no longer exists, which took this writer down
with a READ error at compile time (RF1.0.3).  SYSTEM is still accepted for old
callers; the preamble's `:requires` list is the only declaration of what the
page needs, so it defaults to this system."
  (let* ((elements (eik-page-elements page))
         (page-p (typep page 'eikonal.page:document))
         (fields (and page-p (eikonal.page:document-fields page)))
         (read-only-p (and page-p (eikonal.page:document-read-only-p page)))
         (payload-table (make-hash-table :test #'equal))
         (payloads '())
         (payload-counter 0)
         (*package* (find-package '#:cl-user))
         ;; PF1 pages are plain text: strings print as "…", not #A(...).
         (*print-readably* nil)
         (*print-pretty* t)
         (*print-case* :downcase)
         (*print-circle* nil)
         (*print-right-margin* 100))
    (labels ((collect-payload (format bytes)
               (let* ((key (cons format (coerce bytes 'list)))
                      (entry (gethash key payload-table)))
                 (if entry
                     (list 'eikonal.page:data-ref (first entry))
                     (let ((entry (list (intern (format nil "PAYLOAD-~d"
                                                       (incf payload-counter))
                                                *package*)
                                        format bytes)))
                       (setf (gethash key payload-table) entry)
                       (push entry payloads)
                       (list 'eikonal.page:data-ref (first entry)))))))
      (let ((eikonal.page:*page-payload-collector* #'collect-payload))
        (eikonal.page:write-page-preamble
         stream
         :requires (list system)
         :fields (loop for (key . value) in fields
                       collect (intern (string-upcase key) :keyword)
                       collect value)
         :read-only-p read-only-p)
        (format stream ";; 由 eikonal.latex ~a 导入。~%" +latex-version+)
        (eikonal.page:write-page-form
         (eikonal.page:document-form elements) stream)
        (terpri stream))
      (eikonal.page:write-page-pagedata stream (nreverse payloads)))
    stream))

(defun read-eik-file (path)
  "Load PATH (string or pathname) as a `.eikon` page.  Returns a BASE:DOCUMENT.

BASE:LOAD-DOCUMENT rebinds *DEFAULT-PATHNAME-DEFAULTS* to the file's directory;
a relative pathname would then be resolved twice.  Make it absolute first."
  (base:load-document (uiop:ensure-absolute-pathname (pathname path)
                                                     (uiop:getcwd))))

(defun tex-file->eik-file (tex-path &optional eik-path)
  "Import TEX-PATH into a `.eikon` page, by default next to it."
  (let* ((tex-path (pathname tex-path))
         (eik-path (or eik-path (default-eik-path tex-path)))
         (document (read-tex-file tex-path))
         (page (tex-document->eik-page document)))
    (write-eik-file page eik-path)
    eik-path))

(defun eik-file->tex-file (eik-path &optional tex-path)
  "Export EIK-PATH to a .tex file, by default next to it with type .tex.

This is the .tex-only library entry point.  Use LATEX-EXPORT-FILE (or
M-x latex-export) when a .bbl should also be generated."
  (let* ((eik-path (pathname eik-path))
         (tex-path (or tex-path (default-tex-path eik-path)))
         (page (read-eik-file eik-path))
         (source (eik-page->tex-source page)))
    (with-open-file (out tex-path :direction :output
                                  :if-exists :supersede
                                  :if-does-not-exist :create
                                  :external-format :utf-8)
      (write-string source out))
    tex-path))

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
