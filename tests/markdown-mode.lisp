(defpackage :lem-tests/markdown-mode
  (:use :cl :rove)
  (:import-from :lem-markdown-mode/languages
                :find-mode-by-language-name))
(in-package :lem-tests/markdown-mode)

(defparameter *document*
  (format nil "~{~A~%~}"
          '("# Title" "- item with `code`" "" "```lisp" "(defun f ()" "  \"text\")" "```"
            "## Second" "> quote" "```" "plain" "```" "- **last**" "### End")))

(deftest code-block-languages-name-the-modes-that-are-loaded
  (ok (eq (find-symbol "LISP-MODE" :lem-lisp-mode)
          (find-mode-by-language-name "lisp")))
  (ok (eq (find-symbol "ELISP-MODE" :lem-elisp-mode)
          (find-mode-by-language-name "emacs-lisp")))
  (testing "a language whose mode is not loaded has no mode"
    ;; *language-mode-pairs* is internal: the table under test.
    (let ((lem-markdown-mode/languages::*language-mode-pairs*
            '(("nothing" "LEM-TESTS-NO-SUCH-PACKAGE" "NOTHING-MODE"))))
      (ok (null (find-mode-by-language-name "nothing"))))))

(deftest a-preview-of-an-unknown-type-is-an-editor-error
  (lem:with-current-buffers ()
    (let ((buffer (lem:make-buffer "markdown-preview-test" :temporary t)))
      (ok (signals (lem-markdown-mode/internal:preview buffer :no-such-preview)
                   'lem:editor-error)))))

(defun attribute-at-line (buffer line)
  "The attribute at the start of LINE (1-based) of BUFFER."
  (lem:with-point ((point (lem:buffer-start-point buffer)))
    (lem:line-offset point (1- line))
    (lem:text-property-at point :attribute)))

(deftest a-markdown-block-in-markdown-is-scanned-once
  (lem:with-current-buffers ()
    (let ((buffer (lem:make-buffer "markdown-nested-test" :temporary t)))
      (lem:insert-string (lem:buffer-point buffer)
                         (format nil "~{~A~%~}"
                                 '("# Title"
                                   "```markdown"
                                   "## Inner"
                                   "- item"
                                   "```"
                                   "### After"
                                   "```markdown"
                                   "> not closed")))
      (lem:change-buffer-mode buffer 'lem-markdown-mode:markdown-mode)
      ;; Without the fix this never returns.
      (lem:syntax-scan-region (lem:buffer-start-point buffer)
                              (lem:buffer-end-point buffer))
      (ok (eq 'lem:document-header1-attribute (attribute-at-line buffer 1)))
      (ok (eq 'lem:document-header2-attribute (attribute-at-line buffer 3)))
      (ok (eq 'lem:document-list-attribute (attribute-at-line buffer 4)))
      (ok (eq 'lem:document-header3-attribute (attribute-at-line buffer 6))))))

(defun line-properties (buffer)
  "What the scanner left in each line of BUFFER, as strings to compare."
  (lem:with-point ((point (lem:buffer-start-point buffer)))
    (loop :collect (loop :for column :from 0 :to (length (lem:line-string point))
                         :collect (and (lem:line-offset point 0 column)
                                       (list (lem:text-property-at point :attribute)
                                             (lem:text-property-at point :mode))))
          :while (lem:line-offset point 1))))

(defun scan (buffer)
  (lem:syntax-scan-region (lem:buffer-start-point buffer) (lem:buffer-end-point buffer)))

(defun call-with-document (function &key (scan t))
  (lem:with-current-buffers ()
    (let ((buffer (lem:make-buffer "markdown-scan-test" :temporary t)))
      (lem:insert-string (lem:buffer-point buffer) *document*)
      (lem:change-buffer-mode buffer 'lem-markdown-mode:markdown-mode)
      ;; Where tree-sitter is installed, the mode took its parser instead.
      (let* ((table (lem:buffer-syntax-table buffer))
             (parser (lem:syntax-table-parser table)))
        (unwind-protect
             (progn
               (setf (lem:syntax-table-parser table)
                     (lem-markdown-mode/syntax-parser:make-syntax-parser))
               (setf (lem:buffer-value buffer 'lem-markdown-mode/syntax-parser::code-block-fences)
                     :not-scanned)
               (when scan
                 (scan buffer))
               (funcall function buffer))
          (setf (lem:syntax-table-parser table) parser))))))

(defun edit (buffer line column delete insert)
  "Change BUFFER at LINE (1-based) and scan only that region, as an edit does."
  (lem:with-point ((start (lem:buffer-start-point buffer))
                   (end (lem:buffer-start-point buffer) :left-inserting))
    (lem:line-offset start (1- line) column)
    (lem:move-point end start)
    (lem:delete-character end delete)
    (lem:insert-string end insert)
    (lem:syntax-scan-region start end)))

(deftest scanning-a-change-gives-the-same-as-scanning-everything
  (loop :for (name line column delete insert)
          :in `(("a letter in text" 9 3 0 "a")
                ("a heading becomes text" 8 0 3 "")
                ("a new line" 2 0 0 ,(format nil "# New~%"))
                ("inside a code block" 5 3 0 "x")
                ("a string left open in a code block" 5 0 0 "\"")
                ("a new block" 2 0 0 ,(format nil "```lisp~%(f)~%```~%"))
                ("a block that is not closed" 2 0 0 ,(format nil "```~%"))
                ("the first line of a block goes" 4 0 8 "")
                ("the last line of a block goes" 7 0 4 "")
                ("the language changes" 4 3 4 "json")
                ("a block closed earlier" 5 0 0 ,(format nil "```~%"))
                ("at the end" 15 0 0 "- x"))
        :do (testing name
              (call-with-document
               (lambda (buffer)
                 (edit buffer line column delete insert)
                 (let ((after-edit (line-properties buffer)))
                   (scan buffer)
                   (ok (equal after-edit (line-properties buffer)))))))))

(deftest a-change-does-not-scan-the-rest-of-the-buffer
  (call-with-document
   (lambda (buffer)
     (flet ((mark (line)
              (lem:with-point ((start (lem:buffer-start-point buffer))
                               (end (lem:buffer-start-point buffer)))
                (lem:line-offset start (1- line))
                (lem:line-offset end (1- line) 1)
                (lem:put-text-property start end :attribute 'untouched))))
       (mark 1)
       (mark 14)
       (edit buffer 9 3 0 "a")
       (edit buffer 5 3 0 "x")
       (ok (eq 'untouched (attribute-at-line buffer 1)))
       (ok (eq 'untouched (attribute-at-line buffer 14)))))))

(deftest the-first-scan-is-of-the-whole-buffer
  (call-with-document
   (lambda (buffer)
     (edit buffer 9 3 0 "a")
     (ok (eq 'lem:document-header1-attribute (attribute-at-line buffer 1)))
     (ok (eq 'lem:document-header3-attribute (attribute-at-line buffer 14))))
   :scan nil))
