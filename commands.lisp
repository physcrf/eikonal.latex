;;; User-facing commands and file-to-file entry points.
(cl:in-package #:eikonal.latex)

;;; ---------------------------------------------------------------------------
;;; Paths
;;; ---------------------------------------------------------------------------

(defun prompt-path (prompt &key default)
  "Read a path from the minibuffer.  Return a PATHNAME, or NIL when cancelled.
Relative paths are resolved against the current buffer's directory, then the
process working directory."
  (let ((line (api:read-minibuffer-line
               (clim:frame-standard-input clim:*application-frame*)
               prompt
               :default (and default (namestring default)))))
    (when line
      (let ((trimmed (string-trim '(#\Space #\Tab #\Return #\Newline) line)))
        (when (plusp (length trimmed))
          (let ((given (uiop:parse-native-namestring trimmed)))
            (if (uiop:absolute-pathname-p given)
                given
                (let* ((buffer (api:current-buffer))
                       (file (and buffer (api:buffer-file buffer)))
                       (directory (if file
                                      (uiop:pathname-directory-pathname file)
                                      (uiop:getcwd))))
                  (merge-pathnames given directory)))))))))

(defun current-tex-default ()
  (let* ((buffer (api:current-buffer))
         (file (and buffer (api:buffer-file buffer))))
    (and file
         (member (string-downcase (or (pathname-type file) ""))
                 '("tex" "ltx" "latex")
                 :test #'equal)
         file)))

(defun prompt-directory-default ()
  (let* ((buffer (api:current-buffer))
         (file (and buffer (api:buffer-file buffer))))
    (and file (uiop:pathname-directory-pathname file))))

;;; ---------------------------------------------------------------------------
;;; File entry points
;;; ---------------------------------------------------------------------------

(defun latex-import-file (tex-path &optional eik-path)
  "Import TEX-PATH to EIK-PATH and return the .eikon pathname."
  (tex-file->eik-file tex-path eik-path))

(defun latex-export-file (eik-path &optional tex-path &key (write-bbl t))
  "Export EIK-PATH to TEX-PATH.

When the source contains citations or bibliography declarations, also write a
directly usable <jobname>.bbl from eikonal.ebib.  The .tex is written before the
.bbl: a bibliography error (missing .bib, missing key, biblatex) is signalled
afterwards and no partial .bbl is left behind.  Pass :WRITE-BBL NIL to write
only the .tex.

Returns (values TEX-PATH BBL-PATH-OR-NIL)."
  (let* ((page (read-eik-file eik-path))
         (source (eik-page->tex-source page))
         (tex-path (uiop:ensure-absolute-pathname
                    (pathname (or tex-path
                                  (default-tex-path (pathname eik-path))))
                    (uiop:getcwd)))
         (document (parse-tex-source source))
         (has-bibliography (or (latex-citations document)
                               (latex-bibliography-resources document)))
         (bbl-path nil))
    (with-open-file (out tex-path :direction :output
                                  :if-exists :supersede
                                  :if-does-not-exist :create
                                  :external-format :utf-8)
      (write-string source out))
    (when (and write-bbl has-bibliography)
      ;; Build the whole .bbl before opening the target: a missing key or .bib
      ;; must not leave an empty/partial .bbl behind.
      (let ((body (with-output-to-string (out)
                    (write-latex-bbl
                     document out
                     :base-directory (uiop:pathname-directory-pathname tex-path)))))
        (when (plusp (length body))
          (setf bbl-path (make-pathname :type "bbl" :defaults tex-path))
          (with-open-file (out bbl-path :direction :output
                                        :if-exists :supersede
                                        :if-does-not-exist :create
                                        :external-format :utf-8)
            (write-string body out)))))
    (values tex-path bbl-path)))

(defun latex-import (tex-path &optional eik-path)
  "Function form of M-x latex-import."
  (latex-import-file tex-path eik-path))

(defun latex-export (eik-path &optional tex-path &key (write-bbl t))
  "Function form of M-x latex-export."
  (latex-export-file eik-path tex-path :write-bbl write-bbl))

;;; ---------------------------------------------------------------------------
;;; Commands
;;; ---------------------------------------------------------------------------

(defun default-import-target (tex-path)
  (default-eik-path tex-path))

(api:define-command (com-latex-import :name "latex-import"
                                      :command-table latex-table) ()
  "Import a .tex file into a .eikon page."
  (let* ((default (current-tex-default))
         (source (prompt-path "TeX 文件："
                              :default (or default
                                           (and (prompt-directory-default)
                                                (merge-pathnames "document.tex"
                                                                 (prompt-directory-default)))))))
    (if (null source)
        (api:display-message "取消。")
        (let* ((default-target (default-import-target source))
               (target (prompt-path "写到 .eikon："
                                    :default default-target)))
          (if (null target)
              (api:display-message "取消。")
              (handler-case
                  (progn
                    (latex-import-file source target)
                    (api:display-message "LaTeX 已导入：~a" (namestring target)))
                (error (condition)
                  (api:display-message "导入失败：~a" condition))))))))

(api:define-command (com-latex-export :name "latex-export"
                                      :command-table latex-table) ()
  "Export a .eikon page (legacy .eik paths are still accepted) to a .tex file."
  (let* ((default (let* ((buffer (api:current-buffer))
                         (file (and buffer (api:buffer-file buffer))))
                    (and file
                         (string-equal (or (pathname-type file) "") "eik")
                         file)))
         (source (prompt-path "Eik 文件："
                              :default (or default
                                           (and (prompt-directory-default)
                                                (merge-pathnames "document.eikon"
                                                                 (prompt-directory-default)))))))
    (if (null source)
        (api:display-message "取消。")
        (let ((target (prompt-path "写到 .tex："
                                   :default (default-tex-path source))))
          (if (null target)
              (api:display-message "取消。")
              (handler-case
                  (multiple-value-bind (tex bbl)
                      (latex-export-file source target)
                    (if bbl
                        (api:display-message "LaTeX 已导出：~a；参考文献：~a"
                                             (namestring tex) (namestring bbl))
                        (api:display-message "LaTeX 已导出：~a" (namestring tex))))
                (error (condition)
                  (api:display-message "导出失败（.tex 可能已写出）：~a" condition))))))))

(defun latex-preview-document (source)
  "Parse SOURCE and wrap it as a one-object eikonal document."
  (let* ((document (parse-tex-source source))
         (object (make-latex-document :blocks (tex-document-body document)
                                      :source (tex-document->source document))))
    (api:document-from-elements (list (api:make-inline-object object)))))

(api:define-command (com-latex-preview :name "latex-preview"
                                       :command-table latex-table) ()
  "Preview the current .tex buffer as a read-only document."
  (let ((buffer (api:current-buffer)))
    (if (null buffer)
        (api:display-message "当前没有缓冲区")
        (handler-case
            (progn
              (api:open-document-window
               nil
               :builder (lambda ()
                          (latex-preview-document (api:buffer-text buffer)))
               :title "*LaTeX Preview*")
              (api:display-message "LaTeX 预览已打开"))
          (error (condition)
            (api:display-message "预览失败：~a" condition))))))

(api:define-command (com-latex-import-buffer :name "latex-import-buffer"
                                             :command-table latex-table) ()
  "Preview the current .tex buffer; the first version does not create a new
buffer, it opens the same document in a read-only preview window."
  (com-latex-preview))

(api:define-command (com-latex-physics-report :name "latex-physics-report"
                                              :command-table latex-table) ()
  "Show which physics.sty commands the current buffer uses."
  (let ((buffer (api:current-buffer)))
    (if (null buffer)
        (api:display-message "当前没有缓冲区")
        (let* ((source (api:buffer-text buffer))
               (text (let ((document (parse-tex-source source)))
                       (with-output-to-string (out)
                         (dolist (block (tex-document-body document))
                           (unless (tex-block-verbatim-p block)
                             (write-string (tex-block-raw block) out))))))
               (usage (physics-usage text)))
          (if (null usage)
              (api:display-message "没有找到 physics 命令。")
              (api:display-message
               "physics 命令 ~d 种：~{~a~^ ~}"
               (length usage)
               (mapcar (lambda (pair)
                         (format nil "\\~a×~d" (car pair) (cdr pair)))
                       usage)))))))

;;; Key bindings in latex-mode.
(api:bind-key 'latex-table '((#\c :control) (#\c :control) (#\e :control))
              'com-latex-export)
(api:bind-key 'latex-table '((#\c :control) (#\c :control) (#\i :control))
              'com-latex-import)
(api:bind-key 'latex-table '((#\c :control) (#\c :control) (#\p :control))
              'com-latex-preview)
(api:bind-key 'latex-table '((#\c :control) (#\c :control) (#\f :control))
              'com-latex-physics-report)

;;; Runtime registry entry so `M-x list-packages` and the package loader can see
;;; this checkout even before the system is loaded from disk.
(api:define-runtime-package "latex"
    :version "0.4.0"
    :api-version 13
    :description "LaTeX import/export，含 physics.sty 支持"
    :systems ("eikonal.latex"))
