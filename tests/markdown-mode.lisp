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
