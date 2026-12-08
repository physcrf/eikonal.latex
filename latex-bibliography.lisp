;;; Bibliography integration: eikonal.ebib -> a directly usable .bbl.
;;;
;;; The LaTeX package owns citation syntax and the .bbl container; ebib owns
;;; entries.  This file is the bridge:
;;;
;;;   \bibliographystyle{plain} -> plain numeric output
;;;   \bibliographystyle{unsrt} -> citation-order numeric output
;;;   \bibliography{refs}       -> refs.bib (relative to the .tex directory)
;;;   \addbibresource{refs.bib} -> biblatex source, diagnosed as unsupported
;;;
;;; The first version writes the classic thebibliography format.  It does not
;;; run bibtex/biber and does not interpret .bst files.
(cl:in-package #:eikonal.latex)

;;; ---------------------------------------------------------------------------
;;; Preamble declarations
;;; ---------------------------------------------------------------------------

(defun latex-preamble-command-argument (document command)
  "Last braced argument of \\COMMAND{...} in DOCUMENT, or NIL.

The name is historical: \\bibliographystyle is legal in the body, so the scan
covers preamble + non-verbatim body.  Comments and \\verb spans are skipped."
  (let* ((source (latex-command-scan-text document))
         (limit (length source))
         (index 0)
         (result nil))
    (loop while (< index limit)
          do (let ((character (char source index)))
               (cond
                 ((char= character #\%)
                  (setf index (or (position #\Newline source :start index)
                                  limit)))
                 ((and (char= character #\\)
                       (< (1+ index) limit)
                       (char= (char source (1+ index)) #\\))
                  (incf index 2))
                 ((char= character #\\)
                  (let ((verb-end (physics-skip-verb-at source index)))
                    (if verb-end
                        (setf index (min verb-end limit))
                        (multiple-value-bind (name after)
                            (latex-command-name-at source index)
                          (if (and name (string= name command))
                              (let ((cursor (latex-skip-optional-brackets
                                             source after)))
                                (if (and (< cursor limit)
                                         (char= (char source cursor) #\{))
                                    (let ((close (position #\} source
                                                           :start (1+ cursor))))
                                      (if close
                                          (setf result
                                                (string-trim
                                                 '(#\Space #\Tab #\Newline)
                                                 (subseq source (1+ cursor)
                                                         close))
                                                index (1+ close))
                                          (incf index)))
                                    (incf index)))
                              (incf index))))))
                 (t (incf index)))))
    result))

(defun latex-bibliography-style (document)
  "The \\bibliographystyle of DOCUMENT, defaulting to \"plain\"."
  (or (latex-preamble-command-argument document "bibliographystyle")
      "plain"))

(defun latex-bibliography-format (document)
  "Return :BIBTEX or :BIBLATEX for DOCUMENT.

A document that uses \\addbibresource or \\printbibliography is treated as
biblatex.  biblatex's internal .bbl is version-specific and is not implemented
in the first version; WRITE-LATEX-BBL reports a clear error."
  (let ((source (latex-command-scan-text document))
        (index 0)
        (biblatex nil))
    (loop while (< index (length source))
          do (let ((character (char source index)))
               (cond
                 ((char= character #\%)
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
                        (multiple-value-bind (name after)
                            (latex-command-name-at source index)
                          (declare (ignore after))
                          (if (and name (member name '("addbibresource"
                                                       "printbibliography")
                                                :test #'equal))
                              (progn (setf biblatex t) (incf index))
                              (incf index))))))
                 (t (incf index)))))
    (if biblatex :biblatex :bibtex)))

;;; ---------------------------------------------------------------------------
;;; Resource paths
;;; ---------------------------------------------------------------------------

(defun bibliography-base-directory (base)
  "Normalize BASE to an absolute directory pathname."
  (let* ((base (or base *default-pathname-defaults* (uiop:getcwd)))
         (base (pathname base))
         (directory (if (pathname-name base)
                        (uiop:pathname-directory-pathname base)
                        base)))
    (uiop:ensure-absolute-pathname directory (uiop:getcwd))))

(defun bibliography-resource-path (resource base-directory)
  "Resolve \\bibliography / \\addbibresource RESOURCE against BASE-DIRECTORY.

A resource without a type prefers `.ebib` when it exists (NL1.6), else `.bib`;
an explicit `.ebib`/`.bib` is used as written.  The caller reports a missing
file with the resolved path, so the message names what was actually tried."
  (let* ((path (uiop:ensure-absolute-pathname
                (pathname resource) base-directory))
         (type (pathname-type path)))
    (if type
        path
        (let ((ebib (make-pathname :type "ebib" :defaults path))
              (bib (make-pathname :type "bib" :defaults path)))
          (cond
            ((probe-file ebib) ebib)
            ((probe-file bib) bib)
            (t bib))))))

(defun load-bibliography-database (resources base-directory)
  "Load every RESOURCE into a fresh EBIB database."
  (let ((database (ebib:make-bib-database)))
    (dolist (resource resources)
      (let ((path (bibliography-resource-path resource base-directory)))
        (unless (probe-file path)
          (error 'latex-bibliography-error
                 :message (format nil "找不到参考文献数据库：~a"
                                  (namestring path))
                 :resources (list (namestring path))))
        (handler-case
            (ebib:load-file database path)
          (error (condition)
            (error 'latex-bibliography-error
                   :message (format nil "读取 ~a 失败：~a"
                                    (namestring path) condition)
                   :resources (list (namestring path)))))))
    database))

;;; ---------------------------------------------------------------------------
;;; Entry selection
;;; ---------------------------------------------------------------------------

(defun citation-is-nocite-p (citation)
  (string= (string-downcase (or (getf citation :command) "")) "nocite"))

(defun collect-bibliography-entries (database citations)
  "Return (values ENTRIES MISSING-KEYS) in citation order.

\\nocite{*} adds every entry in database order; \\nocite{key} behaves like a
normal inclusion.  Repeated keys are emitted once."
  (let ((ordered '())
        (seen (make-hash-table :test #'equal))
        (missing '()))
    (labels ((add (entry)
               (let ((key (ebib:bib-entry-key entry)))
                 (unless (gethash key seen)
                   (setf (gethash key seen) t)
                   (push entry ordered)))))
      (dolist (citation citations)
        (dolist (key (getf citation :keys))
          (cond
            ((and (citation-is-nocite-p citation) (string= key "*"))
             (dolist (entry (ebib:all-entries database))
               (add entry)))
            ((string= key "*")
             (pushnew key missing :test #'equal))
            (t
             (let ((entry (ebib:find-entry database key)))
               (if entry
                   (add entry)
                   (pushnew key missing :test #'equal))))))))
    (values (nreverse ordered) (nreverse missing))))

(defun entry-sort-key (entry database)
  (string-downcase
   (format nil "~a~c~a~c~a"
           (or (ebib:entry-author entry :database database) "")
           #\Tab
           (or (ebib:entry-year entry :database database) "")
           #\Tab
           (ebib:bib-entry-key entry))))

(defun sort-bibliography-entries (entries database)
  "Author/year/key order used by the plain numeric style."
  (sort (copy-list entries) #'string-lessp
        :key (lambda (entry) (entry-sort-key entry database))))

;;; ---------------------------------------------------------------------------
;;; Formatting
;;; ---------------------------------------------------------------------------

(defun bbl-field (entry database name)
  (let ((value (ebib:entry-field entry name :database database)))
    (and value (plusp (length value)) value)))

(defun bbl-join (parts &optional (separator ", "))
  (let ((parts (remove nil parts)))
    (when parts
      (format nil (format nil "~~{~~a~~^~a~~}" separator) parts))))

(defun bbl-sentence (value)
  "VALUE with one trailing period, avoiding a doubled period."
  (cond
    ((null value) nil)
    ((and (plusp (length value))
          (member (char value (1- (length value))) '(#\. #\? #\!)
                  :test #'char=))
     value)
    (t (format nil "~a." value))))

(defun format-bbl-entry (entry database)
  "One numeric \\bibitem formatted from EBIB fields.

Field values are LaTeX fragments and are written verbatim; this function only
chooses a simple order and punctuation."
  (let* ((type (string-downcase (ebib:bib-entry-type entry)))
         (author (or (bbl-field entry database "author")
                     (bbl-field entry database "editor")))
         (title (bbl-field entry database "title"))
         (journal (bbl-field entry database "journal"))
         (booktitle (bbl-field entry database "booktitle"))
         (publisher (bbl-field entry database "publisher"))
         (school (bbl-field entry database "school"))
         (institution (bbl-field entry database "institution"))
         (volume (bbl-field entry database "volume"))
         (number (bbl-field entry database "number"))
         (pages (bbl-field entry database "pages"))
         (year (or (bbl-field entry database "year")
                   (ebib:entry-year entry :database database)))
         (note (or (bbl-field entry database "note")
                   (bbl-field entry database "howpublished")))
         (chunks '()))
    (when author
      (push (bbl-sentence author) chunks))
    (when title
      (push (bbl-sentence title) chunks))
    (cond
      ((string= type "article")
       (let* ((volume-part (and volume
                                (if number
                                    (format nil "~a(~a)" volume number)
                                    volume)))
              (volume-pages (cond
                              ((and volume-part pages)
                               (format nil "~a:~a" volume-part pages))
                              (volume-part volume-part)
                              (pages pages))))
         (push (bbl-join (list journal volume-pages year)) chunks)))
      ((member type '("book" "booklet") :test #'equal)
       (push (bbl-join (list publisher school institution year)) chunks))
      ((member type '("inproceedings" "conference" "incollection")
               :test #'equal)
       (push (bbl-join
              (list (and booktitle (format nil "In ~a" booktitle))
                    pages publisher year))
             chunks))
      (t
       (push (bbl-join (list publisher school institution note year)) chunks)))
    (let ((body (bbl-join (nreverse chunks) " \\newblock ")))
      (format nil "\\bibitem{~a}~%~a~%~%"
              (ebib:bib-entry-key entry)
              (if body (bbl-sentence body) "")))))

(defun write-bbl-body (document stream entries style database)
  "Write the classic thebibliography body for ENTRIES."
  (declare (ignore document))
  (let* ((style (string-downcase (or style "plain")))
         (label-width (max 1 (length (princ-to-string (max 1 (length entries)))))))
    (format stream "\\begin{thebibliography}{~d}~%"
            label-width)
    (dolist (entry entries)
      (write-string (format-bbl-entry entry database) stream))
    (format stream "\\end{thebibliography}~%")
    (values entries style)))

;;; ---------------------------------------------------------------------------
;;; The default backend
;;; ---------------------------------------------------------------------------

(defun write-latex-bbl (document stream &key resources citations style
                                          base-directory database)
  "Write a directly usable classic .bbl for DOCUMENT to STREAM.

RESOURCES defaults to LATEX-BIBLIOGRAPHY-RESOURCES, CITATIONS to
LATEX-CITATIONS, STYLE to LATEX-BIBLIOGRAPHY-STYLE.  BASE-DIRECTORY is the
directory relative resources resolve against (the .tex directory).

Signals LATEX-BIBLIOGRAPHY-ERROR for missing resources, missing citation keys, or
a biblatex source.  The caller should not leave a partial .bbl behind: build the
whole body first, then open the target file."
  (let* ((resources (or resources (latex-bibliography-resources document)))
         (citations (or citations (latex-citations document)))
         (style (or style (latex-bibliography-style document))))
    (cond
      ((and (null resources) (null citations))
       nil)
      ;; A registered override may support biblatex or another format.
      (*latex-bbl-writer*
       (funcall *latex-bbl-writer* resources citations stream))
      ((eq (latex-bibliography-format document) :biblatex)
       (error 'latex-bibliography-error
              :message "biblatex 的 .bbl 格式暂不支持；请先用 BibTeX 的 \\bibliography。"
              :resources resources))
      (t
       (let* ((base-directory (bibliography-base-directory base-directory))
              (database (or database
                            (load-bibliography-database resources base-directory))))
         (multiple-value-bind (entries missing)
             (collect-bibliography-entries database citations)
           (when missing
             (error 'latex-bibliography-error
                    :message "有 citation key 在参考文献数据库里找不到。"
                    :keys missing
                    :resources resources))
           (let* ((style-key (string-downcase style))
                  (unsrt-p (string= style-key "unsrt"))
                  (plain-p (string= style-key "plain"))
                  (entries (if unsrt-p
                               entries
                               (sort-bibliography-entries entries database))))
             (unless (or unsrt-p plain-p)
               (warn "参考文献样式 ~a 暂不支持，按 plain numeric 输出。" style))
             (write-bbl-body document stream entries style database)
             entries)))))))

;;; ---------------------------------------------------------------------------
;;; Citation backend for eikonal.ebib
;;; ---------------------------------------------------------------------------

(defun latex-citation-request (citation)
  "Convert a LATEX-CITATIONS plist to an EBIB:CITATION-REQUEST.

One optional argument is a postnote (\cite[chap.~2]{key}); two are pre and
post (\citep[see][chap.~2]{key})."
  (let ((optional (getf citation :optional)))
    (ebib:make-citation-request
     :keys (getf citation :keys)
     :command (getf citation :command)
     :pre (and (= (length optional) 2) (first optional))
     :post (cond ((= (length optional) 2) (second optional))
                 ((= (length optional) 1) (first optional))))))

(defun latex-citation-string (citation)
  "Format one parsed citation through ebib's :LATEX backend."
  (ebib:citation-string (latex-citation-request citation) :backend :latex))

(defun register-latex-citation-backend ()
  "Register :LATEX with ebib so the UI can insert \\cite[...]{...}."
  (ebib:register-citation-backend
   :latex
   :commands (loop for name in *citation-commands*
                   collect (cons name (concatenate 'string "\\" name)))
   :default-command "cite"))

(register-latex-citation-backend)
