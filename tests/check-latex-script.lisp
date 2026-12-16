;;; 正文（非数学模式）上下标导入：\textsuperscript / \textsubscript。
;;;   sbcl --non-interactive --load tests/check-latex-script.lisp
(cl:in-package #:cl-user)

(defparameter *tests-directory*
  (uiop:pathname-directory-pathname *load-truename*))
(defparameter *root*
  (uiop:pathname-parent-directory-pathname *tests-directory*))

(load (merge-pathnames "../../eikonal/dev/bootstrap.lisp" *tests-directory*))

(handler-bind ((warning #'muffle-warning))
  (asdf:load-system "eikonal.latex"))

(load (merge-pathnames "test-support.lisp" *tests-directory*))

(defun script-runs (text)
  (let ((runs '()))
    (dolist (element (eikonal.latex:tex-inline-elements text))
      (when (typep element 'eikonal.document:text-run)
        (push (cons (eikonal.document:node-text element)
                    (eikonal.document:node-attributes element))
              runs)))
    (nreverse runs)))

(defun find-run (runs text script)
  (find-if (lambda (run)
             (and (string= (car run) text)
                  (eq script (getf (cdr run) :script))))
           runs))

(let ((runs (script-runs "H\\textsubscript{2}O and x\\textsuperscript{2}")))
  (check "\\textsubscript 生成 :SCRIPT :SUB run"
         (not (null (find-run runs "2" :sub))))
  (check "\\textsuperscript 生成 :SCRIPT :SUPER run"
         (not (null (find-run runs "2" :super)))))

;; 内层样式不能泄漏到先写的外层文字。
(let* ((runs (script-runs "\\textbf{a \\textit{b} c}"))
       (a (assoc "a " runs :test #'string=))
       (b (assoc "b" runs :test #'string=))
       (c (assoc " c" runs :test #'string=)))
  (check "嵌套样式：外层文字只带 bold"
         (and a (getf (cdr a) :bold) (not (getf (cdr a) :italic))))
  (check "嵌套样式：内层文字带 bold + italic"
         (and b (getf (cdr b) :bold) (getf (cdr b) :italic)))
  (check "嵌套样式：命令后文字只带 bold"
         (and c (getf (cdr c) :bold) (not (getf (cdr c) :italic)))))

(format t "~&@@@ 检查数 = ~d，失败数 = ~d~%" *checks* *failures*)
(if (zerop *failures*)
    (progn (format t "~&@@@ LATEX-SCRIPT-OK~%")
           (finish-output)
           (uiop:quit 0))
    (progn (format t "~&@@@ LATEX-SCRIPT-FAILED~%")
           (finish-output)
           (uiop:quit 1)))
