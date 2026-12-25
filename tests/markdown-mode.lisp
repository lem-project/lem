(defpackage :lem-tests/markdown-mode
  (:use :cl :rove)
  (:import-from :lem-markdown-mode/languages
                :find-mode-by-language-name))
(in-package :lem-tests/markdown-mode)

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
