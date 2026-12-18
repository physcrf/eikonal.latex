;;; TeX AST -> semantic eikonal page elements.
;;;
;;; The importer does not preserve original TeX source.  Headings, paragraphs,
;;; math, cross-references, citations, figures, tables, lists and verbatim
;;; blocks become their eikonal counterparts; unsupported constructs degrade to
;;; visible content and a diagnostic in *LATEX-IMPORT-DIAGNOSTICS*.
(cl:in-package #:eikonal.latex)

(defvar *tex-list-depth* 0
  "Current list nesting depth while projecting list items.")

(defun tex-import-note (severity code control &rest arguments)
  (push (list :severity severity
              :code code
              :message (apply #'format nil control arguments))
        *latex-import-diagnostics*))

(defun %tex-collect-command-groups (text command)
  "Collect the braced arguments of every \\COMMAND in TEXT (comments stripped)."
  (let ((results '())
        (index 0)
        (length (length text)))
    (loop while (< index length)
          do (let ((character (char text index)))
               (if (char= character #\\)
                   (multiple-value-bind (name after) (%tm-read-command-name text index)
                     (if (and name (string= name command))
                         (let ((position (%tm-skip-space text after)))
                           (when (and (< position length)
                                      (char= (char text position) #\*))
                             (setf position (%tm-skip-space text (1+ position))))
                           (dotimes (index 2)
                             (declare (ignore index))
                             (when (and (< position length)
                                        (char= (char text position) #\[))
                               (multiple-value-bind (content next)
                                   (%tm-read-bracket text position)
                                 (declare (ignore content))
                                 (setf position (%tm-skip-space text next)))))
                           (if (and (< position length)
                                    (char= (char text position) #\{))
                               (multiple-value-bind (content next)
                                   (%tm-read-group text position)
                                 (push content results)
                                 (setf index next))
                               (setf index after)))
                         (setf index after)))
                   (incf index))))
    (nreverse results)))

(defun %tex-front-matter-events (text)
  "Return ordered (:author/:affiliation/:thanks/:email/:pacs RAW) events."
  (let ((events '())
        (index 0)
        (length (length text)))
    (loop while (< index length)
          do (let ((character (char text index)))
               (if (char= character #\\)
                   (multiple-value-bind (name after) (%tm-read-command-name text index)
                     (if (member name '("author" "affiliation" "thanks" "email" "pacs")
                                 :test #'string=)
                         (let ((position (%tm-skip-space text after)))
                           (when (and (< position length)
                                      (char= (char text position) #\*))
                             (setf position (%tm-skip-space text (1+ position))))
                           (when (and (< position length)
                                      (char= (char text position) #\[))
                             (multiple-value-bind (content next)
                                 (%tm-read-bracket text position)
                               (declare (ignore content))
                               (setf position (%tm-skip-space text next))))
                           (if (and (< position length)
                                    (char= (char text position) #\{))
                               (multiple-value-bind (content next)
                                   (%tm-read-group text position)
                                 (push (list (intern (string-upcase name) :keyword)
                                             content)
                                       events)
                                 (setf index next))
                               (setf index after)))
                         (setf index after)))
                   (incf index))))
    (nreverse events)))

(defun tex-document-metadata (document)
  "Extract front-matter fields from the preamble and non-verbatim body.

revtex documents put \\title and \\author after \\begin{document}, so both
regions are scanned."
  (let* ((text (tex-strip-comments (latex-command-scan-text document)))
         (events (%tex-front-matter-events text)))
    (list :title (let ((values (%tex-collect-command-groups text "title")))
                   (and values (car (last values))))
          :authors (loop for event in events
                         when (eq (first event) :author)
                           collect (second event))
          :affiliations (loop for event in events
                              when (eq (first event) :affiliation)
                                collect (second event))
          :front-matter events
          :date (let ((values (%tex-collect-command-groups text "date")))
                  (and values (car (last values))))
          :bibliography (latex-bibliography-resources document))))

(defun %tex-page-style-name (context)
  "Pick the page style from the LaTeX class options.

APS/REVTeX classes use numeric citations; everything else keeps the generic
style (author-year).  Only a style already registered in eikonal is used."
  (let* ((raw-options (latex-context-document-class-options context))
         (options (cond
                    ((stringp raw-options) (split-comma-list raw-options))
                    ((listp raw-options) raw-options)
                    (t nil))))
    (if (and (some (lambda (option)
                     (member (string-downcase (string option))
                             '("aps" "prb" "prl" "pre" "rmp")
                             :test #'string=))
                   options)
             (eikonal.eikon:find-eikon-style "numeric"))
        "numeric"
        "generic")))

(defun %tex-page-fields (metadata)
  (let ((fields '()))
    (when (getf metadata :title)
      (push (cons "title" (tex-inline-plain-text (getf metadata :title))) fields))
    (when (getf metadata :date)
      (push (cons "date" (tex-inline-plain-text (getf metadata :date))) fields))
    (let* ((resources (getf metadata :bibliography))
           (resource (first resources)))
      (when resource
        (let* ((base (getf *tex-import-context* :base-directory))
               (path (cond
                       ((pathname-type (uiop:parse-native-namestring resource))
                        resource)
                       (t
                        (let ((ebib (concatenate 'string resource ".ebib"))
                              (bib (concatenate 'string resource ".bib")))
                          (if (probe-file
                               (uiop:merge-pathnames*
                                (uiop:parse-native-namestring ebib) base))
                              ebib
                              bib))))))
          (push (cons "eikonal-bibliography" (%tex-relative-path path)) fields))))
    (let ((style (getf *tex-import-context* :style)))
      (when (and style (not (string-equal style "generic")))
        (push (cons "style" style) fields)))
    (nreverse fields)))

(defun %tex-superscript-label (label)
  "Map numeric LABEL characters to Unicode superscript digits."
  (map 'string
       (lambda (character)
         (case character
           (#\0 (code-char #x2070))
           (#\1 (code-char #x00B9))
           (#\2 (code-char #x00B2))
           (#\3 (code-char #x00B3))
           (#\4 (code-char #x2074))
           (#\5 (code-char #x2075))
           (#\6 (code-char #x2076))
           (#\7 (code-char #x2077))
           (#\8 (code-char #x2078))
           (#\9 (code-char #x2079))
           (otherwise character)))
       label))

(defun %tex-trim-plain (text)
  (string-trim '(#\Space #\Tab #\Newline #\Return) text))

(defun %tex-thanks-authors (thanks)
  "Authors that carry a non-empty \\thanks note."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (entry thanks)
      (let ((plain (%tex-trim-plain (tex-inline-plain-text (first entry)))))
        (when (and (plusp (length plain))
                   (second entry))
          (setf (gethash (second entry) table) t))))
    table))

(defun %tex-author-affiliation-chunks (events)
  "Build authors with superscript xref markers and labeled affiliation blocks."
  (let ((authors '())
        (current nil)
        (thanks '())
        (emails '())
        (pacs '()))
    (dolist (event events)
      (case (first event)
        (:author
         (setf current (list (second event) '()))
         (push current authors))
        (:affiliation
         (when current
           (push (second event) (second current))))
        (:thanks
         (push (list (second event) (and current (first current))) thanks))
        (:email
         (push (list (second event) (and current (first current))) emails))
        (:pacs
         (push (second event) pacs))))
    (setf authors (nreverse authors))
    (let ((affiliation-labels (make-hash-table :test #'equal))
          (affiliation-order '())
          (thanks-authors (%tex-thanks-authors thanks)))
      (dolist (author authors)
        (setf (second author) (nreverse (second author)))
        (dolist (raw (second author))
          (let ((plain (%tex-trim-plain (tex-inline-plain-text raw))))
            (when (and (plusp (length plain))
                       (null (gethash plain affiliation-labels)))
              (let ((label (format nil "~d" (1+ (length affiliation-order)))))
                (setf (gethash plain affiliation-labels) label
                      affiliation-order
                      (append affiliation-order (list (cons plain label)))))))))
      (let ((chunks '()))
        (flet ((add-chunk (chunk)
                 (when chunk
                   (setf chunks (append chunks (list chunk))))))
          ;; Author line, with affiliation labels as superscript xrefs.
          (let ((elements '()))
            (flet ((add (element)
                     (when element
                       (setf elements (append elements (list element))))))
              (loop for (name affiliations) in authors
                    for first-author = t then nil
                    do (progn
                         (unless first-author (add ", "))
                         (dolist (element (tex-inline-elements name))
                           (add element))
                         (let ((labels
                                 (remove-duplicates
                                  (loop for raw in affiliations
                                        for plain = (%tex-trim-plain
                                                     (tex-inline-plain-text raw))
                                        when (plusp (length plain))
                                          collect (gethash plain affiliation-labels))
                                  :test #'equal)))
                           (loop for label in labels
                                 for index from 0
                                 do (add (eikonal.eikon:xref
                                          label
                                          :superscript t
                                          :suffix
                                          (if (< (1+ index) (length labels))
                                              ","
                                              nil))))
                           (when (gethash name thanks-authors)
                             (add (eikonal.document:make-text-run
                                   "∗" :attributes '(:script :super))))))))
              (let ((merged (tex-coalesce-elements elements)))
                (when merged (add-chunk merged))))
          ;; Affiliation paragraph blocks.  Labels are the xref targets.
          (dolist (entry affiliation-order)
            (let* ((plain (car entry))
                   (label (cdr entry))
                   (text (concatenate 'string
                                      (%tex-superscript-label label)
                                      " "
                                      plain)))
              (add-chunk
               (list (eikonal.page:block
                      :paragraph (list text)
                      :attributes (list :label label))))))
          ;; Thanks / emails / PACS keep the usual revtex front matter.
          (let ((seen (make-hash-table :test #'equal)))
            (dolist (entry (nreverse thanks))
              (let ((plain (%tex-trim-plain
                            (tex-inline-plain-text (first entry)))))
                (when (and (plusp (length plain))
                           (null (gethash plain seen)))
                  (setf (gethash plain seen) t)
                  (add-chunk
                   (list (concatenate 'string "∗ " plain)))))))
          (let ((seen (make-hash-table :test #'equal))
                (entries '()))
            (dolist (entry (nreverse emails))
              (let* ((address (%tex-trim-plain
                               (tex-inline-plain-text (first entry))))
                     (author (and (second entry)
                                  (%tex-trim-plain
                                   (tex-inline-plain-text (second entry)))))
                     (key (cons address author)))
                (when (and (plusp (length address))
                           (null (gethash key seen)))
                  (setf (gethash key seen) t)
                  (push (if (and author (plusp (length author)))
                            (format nil "~a (~a)" address author)
                            address)
                        entries))))
            (when entries
              (add-chunk
               (list (concatenate
                      'string "Email: "
                      (format nil "~{~a~^; ~}" (nreverse entries)))))))
          (let ((pacs-texts
                  (remove-duplicates
                   (loop for raw in (nreverse pacs)
                         for plain = (%tex-trim-plain
                                      (tex-inline-plain-text raw))
                         when (plusp (length plain)) collect plain)
                   :test #'equal)))
            (when pacs-texts
              (add-chunk
               (list (concatenate
                      'string "PACS numbers: "
                      (format nil "~{~a~^ ~}" pacs-texts))))))
          chunks)))))

(defun %tex-metadata-chunks (metadata)
  "Front-matter elements: authors, affiliations, thanks, emails and PACS."
  (let ((events (getf metadata :front-matter)))
    (if events
        (%tex-author-affiliation-chunks events)
        (let ((chunks '()))
          (let ((authors (getf metadata :authors)))
            (when authors
              (let ((text (string-trim
                           '(#\Space #\Tab #\Newline #\Return)
                           (format nil "~{~a~^, ~}"
                                   (mapcar #'tex-inline-plain-text authors)))))
                (when (plusp (length text))
                  (push (list text) chunks)))))
          (dolist (affiliation (getf metadata :affiliations))
            (let ((text (string-trim
                         '(#\Space #\Tab #\Newline #\Return)
                         (tex-inline-plain-text affiliation))))
              (when (plusp (length text))
                (push (list text) chunks))))
          (nreverse chunks)))))

;;; ---------------------------------------------------------------------------
;;; Helpers shared by block projectors
;;; ---------------------------------------------------------------------------

(defun %tex-skip-arguments-after (text position optional-count required-count)
  "Skip OPTIONAL-COUNT [...] and REQUIRED-COUNT {...} arguments at POSITION."
  (let ((position (%tm-skip-space text position))
        (length (length text)))
    (when (and (< position length)
               (char= (char text position) #\*))
      (setf position (%tm-skip-space text (1+ position))))
    (dotimes (index optional-count)
      (declare (ignore index))
      (when (and (< position length)
                 (char= (char text position) #\[))
        (multiple-value-bind (content next) (%tm-read-bracket text position)
          (declare (ignore content))
          (setf position (%tm-skip-space text next)))))
    (dotimes (index required-count)
      (declare (ignore index))
      (when (and (< position length)
                 (char= (char text position) #\{))
        (multiple-value-bind (content next) (%tm-read-group text position)
          (declare (ignore content))
          (setf position (%tm-skip-space text next)))))
    position))

(defun %tex-remove-labels (text)
  "Remove \\label{...} from TEXT.  Return (values TEXT LABELS)."
  (let ((labels '())
        (out (make-string-output-stream))
        (index 0)
        (length (length text)))
    (loop while (< index length)
          do (let ((character (char text index)))
               (if (char= character #\\)
                   (multiple-value-bind (name after) (%tm-read-command-name text index)
                     (cond
                       ((null name) (write-char character out) (incf index))
                       ((string= name "label")
                        (let ((position (%tm-skip-space text after)))
                          (if (and (< position length)
                                   (char= (char text position) #\{))
                              (multiple-value-bind (content next)
                                  (%tm-read-group text position)
                                (push content labels)
                                (setf index next))
                              (progn (write-char character out)
                                     (write-string name out)
                                     (setf index after)))))
                       (t (write-char character out)
                          (write-string name out)
                          (setf index after))))
                   (progn (write-char character out) (incf index)))))
    (values (get-output-stream-string out) (nreverse labels))))

(defun %tex-split-leading-labels (text)
  "Remove leading \\label{...} commands.  Return (values TEXT LABELS)."
  (let ((labels '())
        (index 0)
        (length (length text)))
    (loop
      (setf index (%tm-skip-space text index))
      (unless (and (< index length) (char= (char text index) #\\))
        (return))
      (multiple-value-bind (name after) (%tm-read-command-name text index)
        (unless (and name (string= name "label"))
          (return))
        (let ((position (%tm-skip-space text after)))
          (unless (and (< position length)
                       (char= (char text position) #\{))
            (return))
          (multiple-value-bind (content next) (%tm-read-group text position)
            (push content labels)
            (setf index next)))))
    (values (subseq text index) (nreverse labels))))

(defvar *tex-appendix-pending* nil
  "Set by a paragraph's \\appendix and consumed by the next heading.

Bound by TEX-PROJECT-BLOCK-CHUNKS so one import cannot leak its switch into the
next import.")

(defun %tex-preprocess-paragraph (text)
  "Drop front-matter/bibliography commands from a paragraph.
Return (values TEXT BIBLIOGRAPHY-P APPENDIX-P)."
  (let ((bibliography-p nil)
        (appendix-p nil)
        (out (make-string-output-stream))
        (index 0)
        (length (length text)))
    (loop while (< index length)
          do (let ((character (char text index)))
               (if (char= character #\\)
                   (multiple-value-bind (name after) (%tm-read-command-name text index)
                     (cond
                       ((null name)
                        (write-char character out)
                        (incf index))
                       ((member name '("maketitle" "tableofcontents"
                                       "listoffigures" "listoftables"
                                       "appendix")
                                :test #'string=)
                        (when (string= name "appendix")
                          (setf appendix-p t))
                        (setf index (%tex-skip-arguments-after text after 0 0)))
                       ((member name '("title" "author" "affiliation" "date")
                                :test #'string=)
                        (setf index (%tex-skip-arguments-after text after 0 1)))
                       ((member name '("thanks" "email" "pacs") :test #'string=)
                        (setf index (%tex-skip-arguments-after text after 1 1)))
                       ((string= name "bibliographystyle")
                        (setf index (%tex-skip-arguments-after text after 0 1)))
                       ((string= name "bibliography")
                        (setf index (%tex-skip-arguments-after text after 0 1))
                        (setf bibliography-p t))
                       ((string= name "addbibresource")
                        (setf index (%tex-skip-arguments-after text after 1 1)))
                       ((string= name "printbibliography")
                        (setf index (%tex-skip-arguments-after text after 2 0))
                        (setf bibliography-p t))
                       (t
                        (write-char character out)
                        (write-string name out)
                        (setf index after))))
                   (progn (write-char character out) (incf index)))))
    (values (get-output-stream-string out) bibliography-p appendix-p)))

(defun %tex-heading-level (latex-level class)
  (let* ((class (string-downcase (or class "article")))
         (book-p (member class
                         '("book" "report" "memoir" "amsbook" "scrbook"
                           "scrreprt")
                         :test #'string=)))
    (cond
      ((<= latex-level 1) 1)
      (book-p (case latex-level
                (2 2) (3 3) (4 4) (5 5) (6 6) (otherwise 1)))
      (t (case latex-level
           (2 1) (3 2) (4 3) (5 4) (6 5) (otherwise 1))))))

(defun tex-project-block-chunks (blocks)
  "Project BLOCKS to page-element chunks; labels may attach to earlier blocks."
  (let ((chunks '())
        (*tex-appendix-pending* nil))
    (dolist (block blocks)
      (multiple-value-bind (elements labels) (tex-project-block block)
        (dolist (label labels)
          (unless (%tex-attach-label-to-chunks chunks label)
            (tex-import-note :warning :label-without-target
                             "标签 ~a 没有可挂靠的节点" label)))
        (when elements (push elements chunks))))
    (nreverse chunks)))

(defun %tex-attach-label-to-chunks (chunks label)
  (dolist (chunk chunks)
    (let ((target (loop for element in (reverse chunk)
                        when (and (not (eq element :line))
                                  (tex-element-attachable-p element))
                          return element)))
      (when target
        (return-from %tex-attach-label-to-chunks
          (tex-attach-label target label)))))
  nil)

(defun tex-flatten-chunks (chunks)
  (let ((result '()))
    (dolist (chunk chunks)
      (when chunk
        (when result (push :line result))
        (dolist (element chunk) (push element result))))
    (tex-coalesce-elements (tex-remove-extra-lines (nreverse result)))))

(defun tex-remove-extra-lines (elements)
  "Collapse consecutive :LINE elements and trim leading/trailing ones."
  (let ((out '()))
    (dolist (element elements)
      (if (eq element :line)
          (unless (or (null out) (eq (car out) :line))
            (push element out))
          (push element out)))
    (let ((result (nreverse out)))
      (loop while (and result (eq (car result) :line))
            do (setf result (cdr result)))
      (loop while (and result (eq (car (last result)) :line))
            do (setf result (butlast result)))
      result)))

(defun tex-project-fragment (string)
  "Parse and project a fragment (list item, abstract, quote body)."
  (let* ((document (parse-tex-source string))
         (chunks (tex-project-block-chunks (tex-document-body document))))
    (tex-flatten-chunks chunks)))

;;; ---------------------------------------------------------------------------
;;; Inline, headings, paragraphs, math
;;; ---------------------------------------------------------------------------

(defun %tex-heading-element (block)
  (let* ((meta (tex-block-meta block))
         (title (or (getf meta :title-raw) (tex-block-title block) ""))
         (title (tex-strip-comments title)))
    (multiple-value-bind (title labels) (%tex-remove-labels title)
      (let* ((elements (tex-inline-elements title))
             (elements (if elements elements
                           (list (or (tex-block-title block) ""))))
             (level (%tex-heading-level
                     (or (tex-block-level block) 2)
                     (getf *tex-import-context* :class)))
             (appendix-p *tex-appendix-pending*)
             (attributes (append (list :level level)
                                 (when (first labels)
                                   (list :label (first labels)))
                                 (when appendix-p
                                   (list :appendix t)))))
        (setf *tex-appendix-pending* nil)
        (eikonal.page:block :heading elements :attributes attributes)))))

(defun tex-project-paragraph (block)
  (let* ((raw (tex-block-raw block))
         (clean (tex-strip-comments raw)))
    (multiple-value-bind (text bibliography-p appendix-p)
        (%tex-preprocess-paragraph clean)
      (when appendix-p
        (setf *tex-appendix-pending* t))
      (multiple-value-bind (text labels) (%tex-split-leading-labels text)
        (let ((elements (tex-inline-elements text)))
          (when bibliography-p
            (setf elements
                  (append elements
                          (list (eikonal.page:block
                                 :bibliography nil
                                 :attributes (list :title "References"))))))
          (values elements labels))))))

(defun %tex-project-math (block)
  (let* ((meta (tex-block-meta block))
         (environment (tex-block-environment block))
         (source (cond
                   (environment (tex-block-raw block))
                   ((getf meta :body))
                   (t (tex-block-raw block))))
         (expanded (tex-expand-macros (tex-strip-comments source)
                                      (getf *tex-import-context* :macros))))
    (multiple-value-bind (body labels tag) (tex-math-extract-meta expanded)
      (let ((normalized (tex-math-normalize body)))
        (handler-case
            (let* ((node (eikonal.math:latex-string->node normalized))
                   (formula (eikonal.math:make-math-formula
                             node
                             :style :display
                             :label (first labels)
                             :number tag)))
              (list formula))
          (error (condition)
            (tex-import-note :warning :math-import-failed
                             "行间数学无法转换：~a" condition)
            (list (tex-block-raw block))))))))

;;; ---------------------------------------------------------------------------
;;; Code, lists, quotes, front matter
;;; ---------------------------------------------------------------------------

(defun tex-split-lines (string)
  (let ((lines '())
        (start 0))
    (loop
      (let ((newline (position #\Newline string :start start)))
        (push (subseq string start (or newline (length string))) lines)
        (if newline
            (setf start (1+ newline))
            (return))))
    (nreverse lines)))

(defun %tex-code-block-from-text (text)
  (let* ((text (string-trim '(#\Newline #\Return) text))
         (lines (tex-split-lines text)))
    (eikonal.page:block
     :code
     (loop for line in lines
           for first = t then nil
           when (not first) collect :line
           collect (eikonal.document:make-text-run
                    line :attributes (list :code t :code-block t)))
     :attributes (list :code t :code-block t))))

(defun %tex-code-block (block)
  (let ((meta (tex-block-meta block)))
    (%tex-code-block-from-text
     (or (getf meta :body) (tex-block-raw block)))))

(defun %tex-split-list-items (text)
  (let ((items '())
        (item-start nil)
        (item-label nil)
        (index 0)
        (length (length text))
        (brace-depth 0)
        (environment-depth 0))
    (labels ((finish (end)
               (when item-start
                 (push (list :label item-label
                             :content (subseq text item-start end))
                       items))))
      (loop while (< index length)
            do (let ((character (char text index)))
                 (cond
                   ((char= character #\{)
                    (incf brace-depth)
                    (incf index))
                   ((char= character #\})
                    (when (plusp brace-depth) (decf brace-depth))
                    (incf index))
                   ((char= character #\\)
                    (multiple-value-bind (name after)
                        (%tm-read-command-name text index)
                      (cond
                        ((null name) (incf index))
                        ((string= name "item")
                         (if (and (zerop brace-depth) (zerop environment-depth))
                             (progn
                               (finish index)
                               (let ((position (%tm-skip-space text after))
                                     (label nil))
                                 (when (and (< position length)
                                            (char= (char text position) #\[))
                                   (multiple-value-bind (content next)
                                       (%tm-read-bracket text position)
                                     (setf label content
                                           position next)))
                                 (setf item-start (%tm-skip-space text position)
                                       item-label label
                                       index position)))
                             (setf index after)))
                        ((string= name "begin")
                         (let ((position (%tm-skip-space text after)))
                           (if (and (< position length)
                                    (char= (char text position) #\{))
                               (multiple-value-bind (environment next)
                                   (%tm-read-group text position)
                                 (declare (ignore environment))
                                 (incf environment-depth)
                                 (setf index next))
                               (setf index after))))
                        ((string= name "end")
                         (let ((position (%tm-skip-space text after)))
                           (if (and (< position length)
                                    (char= (char text position) #\{))
                               (multiple-value-bind (environment next)
                                   (%tm-read-group text position)
                                 (declare (ignore environment))
                                 (when (plusp environment-depth)
                                   (decf environment-depth))
                                 (setf index next))
                               (setf index after))))
                        (t (setf index after)))))
                   (t (incf index)))))
      (finish length))
    (nreverse items)))

(defun %tex-project-list (environment body)
  (let* ((items (%tex-split-list-items body))
         (ordered (string= environment "enumerate"))
         (depth *tex-list-depth*))
    (loop for item in items
          for number from 1
          collect
          (let* ((label (getf item :label))
                 (marker (cond
                           (label (tex-inline-plain-text label))
                           (ordered (format nil "~d." number))
                           (t nil)))
                 (children (let ((*tex-list-depth* (1+ depth)))
                             (tex-project-fragment (getf item :content)))))
            (eikonal.page:block
             :list-item children
             :attributes (append (list :ordered ordered
                                       :indent (* 2 depth))
                                 (when marker (list :marker marker))))))))

(defun %tex-abstract-elements (body)
  (let ((label (eikonal.document:make-text-run
                "Abstract" :attributes (list :bold t)))
        (content (tex-project-fragment body)))
    (list* label :line content)))

;;; ---------------------------------------------------------------------------
;;; Figures and tables
;;; ---------------------------------------------------------------------------

(defun %tex-extract-command (text command &key (optional-count 0))
  "Remove every \\COMMAND call from TEXT.  Return (values REMAINING CONTENTS)."
  (let ((contents '())
        (out (make-string-output-stream))
        (index 0)
        (length (length text)))
    (loop while (< index length)
          do (let ((character (char text index)))
               (if (char= character #\\)
                   (multiple-value-bind (name after) (%tm-read-command-name text index)
                     (cond
                       ((null name) (write-char character out) (incf index))
                       ((string= name command)
                        (let ((position (%tm-skip-space text after)))
                          (when (and (< position length)
                                     (char= (char text position) #\*))
                            (setf position (%tm-skip-space text (1+ position))))
                          (dotimes (index optional-count)
                            (declare (ignore index))
                            (when (and (< position length)
                                       (char= (char text position) #\[))
                              (multiple-value-bind (content next)
                                  (%tm-read-bracket text position)
                                (declare (ignore content))
                                (setf position (%tm-skip-space text next)))))
                          (if (and (< position length)
                                   (char= (char text position) #\{))
                              (multiple-value-bind (content next)
                                  (%tm-read-group text position)
                                (push content contents)
                                (setf index next))
                              (progn (write-char character out)
                                     (write-string name out)
                                     (setf index after)))))
                       (t
                        (write-char character out)
                        (when name (write-string name out))
                        (setf index after))))
                   (progn (write-char character out) (incf index)))))
    (values (get-output-stream-string out) (nreverse contents))))

(defun %tex-extract-includegraphics (text)
  (let ((images '())
        (out (make-string-output-stream))
        (index 0)
        (length (length text)))
    (loop while (< index length)
          do (let ((character (char text index)))
               (if (char= character #\\)
                   (multiple-value-bind (name after) (%tm-read-command-name text index)
                     (if (and name (string= name "includegraphics"))
                         (multiple-value-bind (image next)
                             (%tex-includegraphics-element text after)
                           (when image (push image images))
                           (setf index (or next after)))
                         (progn
                           (write-char character out)
                           (when name (write-string name out))
                           (setf index after))))
                   (progn (write-char character out) (incf index)))))
    (values (get-output-stream-string out) (nreverse images))))

(defun %tex-find-matching-environment-end (text start begin end)
  "Find the END marker matching the BEGIN marker at the environment body
that starts at START.  Nested environments of the same name are counted."
  (let ((depth 1)
        (cursor start))
    (loop
      (let ((next-begin (search begin text :start2 cursor))
            (next-end (search end text :start2 cursor)))
        (cond
          ((null next-end) (return nil))
          ((and next-begin (< next-begin next-end))
           (incf depth)
           (setf cursor (+ next-begin (length begin))))
          (t
           (decf depth)
           (if (zerop depth)
               (return next-end)
               (setf cursor (+ next-end (length end))))))))))

(defun %tex-extract-subfigure-environments (text)
  "Remove top-level \\begin{subfigure} / \\begin{subfigure*} blocks.
Return (values REMAINING BODIES)."
  (let ((out (make-string-output-stream))
        (bodies '())
        (start 0)
        (length (length text)))
    (loop
      (let* ((plain (search "\\begin{subfigure}" text :start2 start))
             (starred (search "\\begin{subfigure*}" text :start2 start))
             (position (cond ((null plain) starred)
                             ((null starred) plain)
                             ((<= plain starred) plain)
                             (t starred))))
        (if (null position)
            (progn (write-string text out :start start) (return))
            (let* ((is-starred (and starred
                                    (or (null plain) (< starred plain))))
                   (environment (if is-starred "subfigure*" "subfigure"))
                   (begin (format nil "\\begin{~a}" environment))
                   (end (format nil "\\end{~a}" environment))
                   (body-start (+ position (length begin)))
                   (body-end (%tex-find-matching-environment-end
                              text body-start begin end)))
              (if (null body-end)
                  (progn (write-string text out :start start) (return))
                  (progn
                    (write-string text out :start start :end position)
                    (push (subseq text body-start body-end) bodies)
                    (setf start (+ body-end (length end)))))))))
    (values (get-output-stream-string out) (nreverse bodies))))

(defun %tex-subfigure-command-caption (name optionals)
  (let ((optionals (nreverse optionals)))
    (cond
      ((null optionals) nil)
      ((string= name "subfigure") (first optionals))
      (t (car (last optionals))))))

(defun %tex-extract-subfigure-commands (text)
  "Remove \\subfloat[CAPTION]{BODY} and \\subfigure[CAPTION]{BODY}.
Return (values REMAINING UNITS); each unit is a plist with :BODY and
:CAPTION.  These are the common subfig/subfigure package spellings."
  (let ((out (make-string-output-stream))
        (units '())
        (index 0)
        (length (length text)))
    (loop while (< index length)
          do (let ((character (char text index)))
               (if (char= character #\\)
                   (multiple-value-bind (name after)
                       (%tm-read-command-name text index)
                     (cond
                       ((null name)
                        (write-char character out)
                        (incf index))
                       ((member name '("subfloat" "subfigure")
                                :test #'string=)
                        (let ((position (%tm-skip-space text after))
                              (optionals '()))
                          (when (and (< position length)
                                     (char= (char text position) #\*))
                            (setf position (%tm-skip-space text (1+ position))))
                          (loop while (and (< position length)
                                           (char= (char text position) #\[))
                                do (multiple-value-bind (content next)
                                       (%tm-read-bracket text position)
                                     (push content optionals)
                                     (setf position (%tm-skip-space text next))))
                          (if (and (< position length)
                                   (char= (char text position) #\{))
                              (multiple-value-bind (body next)
                                  (%tm-read-group text position)
                                (push (list :body body
                                            :caption
                                            (%tex-subfigure-command-caption
                                             name optionals))
                                      units)
                                (setf index next))
                              (progn
                                (write-char character out)
                                (write-string name out)
                                (setf index after)))))
                       (t
                        (write-char character out)
                        (write-string name out)
                        (setf index after))))
                   (progn (write-char character out) (incf index)))))
    (values (get-output-stream-string out) (nreverse units))))

(defun %tex-figure-unit-parts (body)
  "Extract (values IMAGES CAPTION LABEL) from one figure/subfigure body."
  (let ((body (tex-strip-comments body)))
    (multiple-value-bind (body labels)
        (%tex-extract-command body "label")
      (multiple-value-bind (body captions)
          (%tex-extract-command body "caption" :optional-count 1)
        (multiple-value-bind (body images)
            (%tex-extract-includegraphics body)
          (declare (ignore body))
          (values images
                  (and captions (tex-inline-caption-text (first captions)))
                  (first labels)))))))

(defun %tex-figure-elements (block body)
  (let* ((body (tex-strip-comments body))
         (body (%tex-strip-leading-optional body)))
    (multiple-value-bind (body environment-units)
        (%tex-extract-subfigure-environments body)
      (multiple-value-bind (body command-units)
          (%tex-extract-subfigure-commands body)
        (multiple-value-bind (outer-images outer-caption outer-label)
            (%tex-figure-unit-parts body)
          (let ((specs '())
                (subfigure-count 0)
                (outer-attached-p nil))
            (labels ((add-images (images caption label)
                       "Queue one figure spec per image; only the first image
in a group carries the group's caption and label."
                       (loop for image in images
                             for first = t then nil
                             do (push (list :image image
                                            :caption (if first
                                                         (or caption "")
                                                         "")
                                            :label (if first label nil))
                                      specs))))
              (dolist (unit-body environment-units)
                (incf subfigure-count)
                (multiple-value-bind (images caption label)
                    (%tex-figure-unit-parts unit-body)
                  (when images (add-images images caption label))))
              (dolist (unit command-units)
                (incf subfigure-count)
                (multiple-value-bind (images caption label)
                    (%tex-figure-unit-parts (getf unit :body))
                  (when images
                    (add-images images
                                (or caption (getf unit :caption))
                                label))))
              (when outer-images
                (add-images outer-images outer-caption outer-label)
                (setf outer-attached-p t))
              (let ((specs (nreverse specs)))
                (cond
                  ((null specs)
                   (tex-import-note
                    :warning :figure-without-image
                    "figure 环境没有 includegraphics；整块按代码保留")
                   (let ((code (%tex-code-block-from-text
                                (tex-block-raw block))))
                     (when outer-label (tex-attach-label code outer-label))
                     (list code)))
                  (t
                   ;; One image can carry the outer caption/label when its
                   ;; own subfigure has neither.
                   (when (and (not outer-attached-p)
                              (= (length specs) 1))
                     (let ((spec (first specs)))
                       (when (and outer-caption
                                  (zerop (length (getf spec :caption))))
                         (setf (getf spec :caption) outer-caption
                               outer-caption nil))
                       (when (and outer-label (null (getf spec :label)))
                         (setf (getf spec :label) outer-label
                               outer-label nil))))
                   (let ((figures
                           (mapcar
                            (lambda (spec)
                              (eikonal.eikon:make-figure
                               (getf spec :image)
                               :caption (getf spec :caption)
                               :label (getf spec :label)))
                            specs))
                         (outer-paragraph nil))
                     (when (and (> subfigure-count 0)
                                (not outer-attached-p)
                                (or outer-caption outer-label))
                       (setf outer-paragraph
                             (eikonal.page:block
                              :paragraph
                              (when outer-caption
                                (list outer-caption))
                              :attributes
                              (when outer-label
                                (list :label outer-label))))
                       (tex-import-note
                        :warning :figure-outer-caption
                        "figure 外层 caption/label 无法挂到多个子图，按段落保留"))
                     (when (> (length specs) 1)
                       (tex-import-note
                        :warning :multiple-figures
                        "figure 环境含 ~d 张图，按 ~d 个 figure 对象导入"
                        (length specs) (length specs)))
                     (if outer-paragraph
                         (append figures (list outer-paragraph))
                         figures))))))))))))

(defun %tex-strip-leading-optional (text)
  (let ((position (%tm-skip-space text 0)))
    (if (and (< position (length text))
             (char= (char text position) #\[))
        (multiple-value-bind (content next) (%tm-read-bracket text position)
          (declare (ignore content))
          (subseq text next))
        text)))

(defun %tex-find-subtabular (text)
  (let ((start nil)
        (environment nil))
    (dolist (candidate '("tabular" "tabular*"))
      (let* ((marker (format nil "\\begin{~a}" candidate))
             (position (search marker text)))
        (when (and position (or (null start) (< position start)))
          (setf start position
                environment candidate))))
    (when start
      (let* ((begin-marker (format nil "\\begin{~a}" environment))
             (end-marker (format nil "\\end{~a}" environment))
             (content-start (+ start (length begin-marker)))
             (end (search end-marker text :start2 content-start)))
        (when end
          (values environment (subseq text content-start end)))))))

(defun %tex-tabular-spec-and-body (environment text)
  (let ((position (%tm-skip-space text 0))
        (length (length text)))
    (when (and (< position length)
               (char= (char text position) #\[))
      (multiple-value-bind (content next) (%tm-read-bracket text position)
        (declare (ignore content))
        (setf position (%tm-skip-space text next))))
    (when (string= environment "tabular*")
      (if (and (< position length)
               (char= (char text position) #\{))
          (multiple-value-bind (content next) (%tm-read-group text position)
            (declare (ignore content))
            (setf position (%tm-skip-space text next)))
          (setf position length)))
    (if (and (< position length)
             (char= (char text position) #\{))
        (multiple-value-bind (spec next) (%tm-read-group text position)
          (values spec (subseq text next)))
        (values "" text))))

(defun %tex-tabular-aligns (spec)
  (let ((aligns '())
        (index 0)
        (length (length spec)))
    (loop while (< index length)
          do (let ((character (char spec index)))
               (cond
                 ((member character '(#\Space #\Tab #\Newline #\|)
                          :test #'char=)
                  (incf index))
                 ((member character '(#\l #\c #\r) :test #'char=)
                  (push (ecase character
                          (#\l :left) (#\c :center) (#\r :right))
                        aligns)
                  (incf index))
                 ((member character '(#\p #\m #\b #\X) :test #'char=)
                  (if (member character '(#\p #\m #\b) :test #'char=)
                      (let ((position (%tm-skip-space spec (1+ index))))
                        (if (and (< position length)
                                 (char= (char spec position) #\{))
                            (multiple-value-bind (content next)
                                (%tm-read-group spec position)
                              (declare (ignore content))
                              (setf index next))
                            (incf index)))
                      (incf index))
                  (push :left aligns))
                 ((member character '(#\> #\< #\@) :test #'char=)
                  (let ((position (%tm-skip-space spec (1+ index))))
                    (if (and (< position length)
                             (char= (char spec position) #\{))
                        (multiple-value-bind (content next)
                            (%tm-read-group spec position)
                          (declare (ignore content))
                          (setf index next))
                        (incf index))))
                 (t (incf index)))))
    (nreverse aligns)))

(defun %tex-clean-table-cell (text)
  (let ((out (make-string-output-stream))
        (index 0)
        (length (length text)))
    (loop while (< index length)
          do (let ((character (char text index)))
               (if (char= character #\\)
                   (multiple-value-bind (name after) (%tm-read-command-name text index)
                     (cond
                       ((null name) (write-char character out) (incf index))
                       ((member name '("hline" "toprule" "midrule" "bottomrule")
                                :test #'string=)
                        (setf index after))
                       ((member name '("cline" "cmidrule") :test #'string=)
                        (setf index (%tex-skip-arguments-after text after 0 1)))
                       ((string= name "addlinespace")
                        (setf index (%tex-skip-arguments-after text after 1 0)))
                       ((member name '("multicolumn" "multirow") :test #'string=)
                        (let ((position after)
                              (arguments '()))
                          (dotimes (k 3)
                            (declare (ignore k))
                            (multiple-value-bind (content next)
                                (%tm-read-argument-raw text position)
                              (push content arguments)
                              (setf position next)))
                          (write-string (%tex-clean-table-cell (first arguments)) out)
                          (setf index position)))
                       (t
                        (write-char character out)
                        (write-string name out)
                        (setf index after))))
                   (progn (write-char character out) (incf index)))))
    (get-output-stream-string out)))

(defun %tex-split-table-rows (text)
  (let ((rows '())
        (start 0)
        (index 0)
        (length (length text))
        (brace-depth 0))
    (loop while (< index length)
          do (let ((character (char text index)))
               (cond
                 ((char= character #\{) (incf brace-depth) (incf index))
                 ((char= character #\})
                  (when (plusp brace-depth) (decf brace-depth))
                  (incf index))
                 ((char= character #\\)
                  (multiple-value-bind (name after) (%tm-read-command-name text index)
                    (if (and name (string= name "\\") (zerop brace-depth))
                        (progn
                          (push (subseq text start index) rows)
                          (let ((position after))
                            (when (and (< position length)
                                       (char= (char text position) #\*))
                              (incf position))
                            (let ((spaced (%tm-skip-space text position)))
                              (when (and (< spaced length)
                                         (char= (char text spaced) #\[))
                                (multiple-value-bind (content next)
                                    (%tm-read-bracket text spaced)
                                  (declare (ignore content))
                                  (setf position next))))
                            (setf start position
                                  index position)))
                        (if name (setf index after) (incf index)))))
                 (t (incf index)))))
    (push (subseq text start length) rows)
    (nreverse rows)))

(defun %tex-split-table-cells (text)
  (let ((cells '())
        (start 0)
        (index 0)
        (length (length text))
        (brace-depth 0))
    (loop while (< index length)
          do (let ((character (char text index)))
               (cond
                 ((char= character #\{) (incf brace-depth) (incf index))
                 ((char= character #\})
                  (when (plusp brace-depth) (decf brace-depth))
                  (incf index))
                 ((char= character #\\)
                  (multiple-value-bind (name after) (%tm-read-command-name text index)
                    (if name (setf index after) (incf index))))
                 ((and (char= character #\&) (zerop brace-depth))
                  (push (subseq text start index) cells)
                  (setf start (1+ index)
                        index (1+ index)))
                 (t (incf index)))))
    (push (subseq text start length) cells)
    (nreverse cells)))

(defun %tex-tabular-elements (environment content &key caption label)
  (multiple-value-bind (spec body) (%tex-tabular-spec-and-body environment content)
    (let* ((aligns (%tex-tabular-aligns spec))
           (rows (%tex-split-table-rows body))
           (row-elements
             (loop for row in rows
                   for cleaned = (%tex-clean-table-cell row)
                   for trimmed = (string-trim
                                  '(#\Space #\Tab #\Newline #\Return)
                                  cleaned)
                   unless (zerop (length trimmed))
                     collect
                     (eikonal.page:block
                      :table-row
                      (loop for cell in (%tex-split-table-cells trimmed)
                            for elements = (tex-inline-elements
                                            (%tex-clean-table-cell cell))
                            collect (eikonal.page:block
                                     :table-cell
                                     (if elements elements
                                         (list (eikonal.document:make-text-run "")))
                                     :attributes nil))
                      :attributes nil))))
      (if row-elements
          (list (eikonal.page:block
                 :table row-elements
                 :attributes (append
                              (when aligns (list :aligns aligns))
                              (when caption (list :caption caption))
                              (when label (list :label label)))))
          (progn
            (tex-import-note :warning :empty-table "表格没有可用的行")
            (list (%tex-code-block-from-text content)))))))

(defun %tex-table-environment-elements (block body)
  (let* ((body (tex-strip-comments body))
         (body (%tex-strip-leading-optional body)))
    (multiple-value-bind (body labels) (%tex-extract-command body "label")
      (multiple-value-bind (body captions)
          (%tex-extract-command body "caption" :optional-count 1)
        (multiple-value-bind (environment content) (%tex-find-subtabular body)
          (if environment
              (%tex-tabular-elements
               environment content
               :caption (and captions
                              (tex-inline-caption-text (first captions)))
               :label (first labels))
              (progn
                (tex-import-note :warning :table-without-tabular
                                 "table 环境没有 tabular；整块按代码保留")
                (list (%tex-code-block-from-text (tex-block-raw block))))))))))

;;; ---------------------------------------------------------------------------
;;; Environment dispatch and document entry points
;;; ---------------------------------------------------------------------------

(defun %tex-project-environment (block)
  (let* ((name (string-downcase (or (tex-block-environment block) "")))
         (meta (tex-block-meta block))
         (body (or (getf meta :body) "")))
    (cond
      ((member name '("figure" "figure*") :test #'string=)
       (%tex-figure-elements block body))
      ((member name '("table" "table*") :test #'string=)
       (%tex-table-environment-elements block body))
      ((member name '("tabular" "tabular*") :test #'string=)
       (%tex-tabular-elements name body))
      ((member name '("itemize" "enumerate" "description") :test #'string=)
       (%tex-project-list name body))
      ((member name '("quote" "quotation" "verse") :test #'string=)
       (list (eikonal.page:block :quote (tex-project-fragment body)
                                 :attributes nil)))
      ((string= name "abstract")
       (%tex-abstract-elements body))
      ((string= name "thebibliography")
       (list (eikonal.page:block :bibliography nil
                                 :attributes (list :title "References"))))
      ((member name '("center" "flushleft" "flushright" "minipage" "adjustwidth")
               :test #'string=)
       (tex-project-fragment body))
      (t
       (tex-import-note :warning :unknown-environment
                        "未语义化的环境 ~a：整块按代码保留" name)
       (list (%tex-code-block-from-text (tex-block-raw block)))))))

(defun tex-project-block (block)
  "Return (values ELEMENTS LABELS-TO-ATTACH-TO-PREVIOUS)."
  (let ((kind (tex-block-kind block)))
    (case kind
      (:section
       (values (list (%tex-heading-element block)) nil))
      (:paragraph
       (tex-project-paragraph block))
      (:math
       (values (%tex-project-math block) nil))
      (:verbatim
       (values (list (%tex-code-block block)) nil))
      (:environment
       (cond
         ((tex-block-math-p block)
          (values (%tex-project-math block) nil))
         ((tex-block-verbatim-p block)
          (values (list (%tex-code-block block)) nil))
         (t
          (values (%tex-project-environment block) nil))))
      (:comment (values nil nil))
      (:raw (values nil nil))
      (otherwise
       (tex-import-note :warning :unknown-block
                        "未知块 ~s 已跳过" kind)
       (values nil nil)))))

(defun %tex-caption-bibliography-database (metadata base-directory)
  (let ((resources (getf metadata :bibliography)))
    (when resources
      (handler-case
          (handler-bind ((warning #'muffle-warning))
            (load-bibliography-database resources base-directory))
        (error () nil)))))

(defun %tex-caption-label-map (index)
  (let ((map (make-hash-table :test #'equal)))
    (maphash
     (lambda (label entry)
       (let ((number (eikonal.eikon:cross-reference-entry-number entry)))
         (when number
           (setf (gethash label map) number))))
     (eikonal.eikon:cross-reference-index-by-label index))
    map))

(defun %tex-caption-citation-map (index)
  (let ((map (make-hash-table :test #'equal)))
    (maphash
     (lambda (key record)
       (setf (gethash key map)
             (list :number (getf record :number)
                   :label (getf record :label))))
     (eikonal.eikon:cross-reference-index-citations index))
    map))

(defun %tex-caption-resolution (page eikon-path bibliography)
  "Build a provisional document from PAGE and return caption lookup tables."
  (when eikon-path
    (handler-case
        (let ((document
                (eikonal.eikon:eikon-document-from-page page :path eikon-path)))
          (when bibliography
            (setf (eikonal.eikon:eikon-document-bibliography-database document)
                  bibliography))
          (let ((index (eikonal.eikon:eikon-cross-reference-index document)))
            (list :labels (%tex-caption-label-map index)
                  :citations (%tex-caption-citation-map index))))
      (error () nil))))

(defun %tex-build-page (document metadata context)
  (let* ((*tex-import-context* context)
         (body-chunks (tex-project-block-chunks (tex-document-body document)))
         (chunks (append (%tex-metadata-chunks metadata) body-chunks))
         (elements (tex-flatten-chunks chunks))
         (page (make-instance 'eikonal.page:document :elements elements)))
    (setf (eikonal.page:document-fields page) (%tex-page-fields metadata))
    page))

(defun tex-document->eikon-page (document &key base-directory eikon-path)
  "Project a TEX-DOCUMENT into a semantic .eikon page.
Return (values PAGE DIAGNOSTICS)."
  (let* ((base-directory
           (uiop:ensure-directory-pathname
            (or base-directory (uiop:getcwd))))
         (target-directory
           (if eikon-path
               (uiop:pathname-directory-pathname
                (uiop:ensure-absolute-pathname (pathname eikon-path) (uiop:getcwd)))
               base-directory))
         (context (tex-document-context document))
         (macros (tex-parse-macros (tex-document-preamble document)))
         (*tex-import-context*
           (list :macros macros
                 :base-directory base-directory
                 :target-directory target-directory
                 :class (latex-context-document-class context)
                 :style (%tex-page-style-name context)))
         (metadata (tex-document-metadata document))
         (bibliography
           (%tex-caption-bibliography-database metadata base-directory))
         (resolution nil))
    ;; Caption refs/citations need numbers, which are derived from the page
    ;; numbering.  Build a provisional page, derive its index, then build the
    ;; final page with that lookup table.
    (when eikon-path
      (let ((*latex-import-diagnostics* '())
            (*tex-caption-label-numbers* nil)
            (*tex-caption-citation-records* nil)
            (*tex-caption-bibliography* bibliography))
        (let ((provisional
                (%tex-build-page document metadata *tex-import-context*)))
          (setf resolution
                (%tex-caption-resolution provisional eikon-path bibliography)))))
    (let ((*latex-import-diagnostics* '())
          (*tex-caption-label-numbers* (getf resolution :labels))
          (*tex-caption-citation-records* (getf resolution :citations))
          (*tex-caption-bibliography* bibliography))
      (let ((page (%tex-build-page document metadata *tex-import-context*)))
        (values page (nreverse *latex-import-diagnostics*))))))

(defun tex-source->eikon-page (source &key base-directory eikon-path)
  "Parse SOURCE and return a semantic .eikon page."
  (tex-document->eikon-page (parse-tex-source source)
                          :base-directory base-directory
                          :eikon-path eikon-path))

(defun make-latex-page (document)
  "Alias kept for symmetry with other packages: AST -> semantic page."
  (tex-document->eikon-page document))
