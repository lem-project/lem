(defpackage :lem-tests/yaml-mode
  (:use :cl :rove :lem)
  (:import-from :lem-yaml-mode
                :make-tmlanguage-yaml))
(in-package :lem-tests/yaml-mode)

;;; The tmlanguage of yaml-mode highlights YAML when tree-sitter is not
;;; available, so these tests use it whether or not tree-sitter is.

(defun make-scanned-buffer (content)
  "Return a temporary buffer of CONTENT scanned with the tmlanguage of yaml-mode."
  (let* ((syntax-table (make-syntax-table))
         (buffer (make-buffer "*yaml-test*"
                              :temporary t
                              :enable-undo-p nil
                              :syntax-table syntax-table)))
    (set-syntax-parser syntax-table (make-tmlanguage-yaml))
    (setf (variable-value 'enable-syntax-highlight :buffer buffer) t)
    (insert-string (buffer-point buffer) content)
    (syntax-scan-region (buffer-start-point buffer) (buffer-end-point buffer))
    buffer))

(defun attribute-at (buffer line text)
  "Return the attribute at the first TEXT of LINE (1-based) in BUFFER."
  (with-point ((point (buffer-point buffer)))
    (move-to-line point line)
    (let ((column (search text (line-string point))))
      (assert column () "~S is not in line ~D" text line)
      (line-offset point 0 column)
      (text-property-at point :attribute))))

(deftest block-scalar-is-a-string
  (let ((buffer (make-scanned-buffer
                 "rules:
  - name: rule_one
    prompt: |
      Exception: In `.asd` files, don't flag (loop for x in list).
      Keys: values, [brackets] and # signs are text here.

      After a blank line, still text.
  - name: rule_two
    prompt: >-
      Folded text.
top: true
")))
    (testing "the lines of a block scalar are strings"
      (ok (eq 'syntax-string-attribute (attribute-at buffer 4 "Exception")))
      (ok (eq 'syntax-string-attribute (attribute-at buffer 4 "don't")))
      (ok (eq 'syntax-string-attribute (attribute-at buffer 4 "list)")))
      (ok (eq 'syntax-string-attribute (attribute-at buffer 5 "Keys")))
      (ok (eq 'syntax-string-attribute (attribute-at buffer 5 "# signs")))
      (ok (eq 'syntax-string-attribute (attribute-at buffer 7 "After")))
      (ok (eq 'syntax-string-attribute (attribute-at buffer 10 "Folded"))))
    (testing "the line of the indicator keeps its key"
      (ok (eq 'syntax-function-name-attribute (attribute-at buffer 3 "prompt")))
      (ok (eq 'syntax-builtin-attribute (attribute-at buffer 3 "|"))))
    (testing "the block scalar ends at a line indented less"
      (ok (eq 'syntax-builtin-attribute (attribute-at buffer 8 "-")))
      (ok (eq 'syntax-function-name-attribute (attribute-at buffer 8 "name")))
      (ok (null (attribute-at buffer 8 "rule_two")))
      (ok (eq 'syntax-function-name-attribute (attribute-at buffer 11 "top")))
      (ok (eq 'syntax-keyword-attribute (attribute-at buffer 11 "true"))))))

(deftest block-scalar-of-a-sequence-entry
  (let ((buffer (make-scanned-buffer
                 "steps:
  - run: |
      echo: hi
    shell: bash
  - |
    entry: text
  - name: last
")))
    (testing "the block scalar of `- key: |' ends at the next key of its entry"
      (ok (eq 'syntax-function-name-attribute (attribute-at buffer 2 "run")))
      (ok (eq 'syntax-string-attribute (attribute-at buffer 3 "echo")))
      (ok (eq 'syntax-function-name-attribute (attribute-at buffer 4 "shell")))
      (ok (null (attribute-at buffer 4 "bash"))))
    (testing "the block scalar of `- |' ends at the next entry"
      (ok (eq 'syntax-string-attribute (attribute-at buffer 6 "entry")))
      (ok (eq 'syntax-function-name-attribute (attribute-at buffer 7 "name"))))))

(deftest unrecognized-block-scalars-do-not-hide-the-lines-below
  (let ((buffer (make-scanned-buffer
                 "- - |
    text
  - other: 1
key:
  |
  text: here
")))
    (testing "`- - |' is not taken for a block scalar ending at the outer entry"
      (ok (eq 'syntax-builtin-attribute (attribute-at buffer 3 "-")))
      (ok (eq 'syntax-function-name-attribute (attribute-at buffer 3 "other"))))
    (testing "`|' alone on its line is not taken for a block scalar"
      (ok (eq 'syntax-function-name-attribute (attribute-at buffer 4 "key"))))))

(deftest plain-scalars
  (let ((buffer (make-scanned-buffer
                 "system_prompt: You are a reviewer, of Lem-specific code.
url: http://example.com:8080/a#b
note: don't stop here
quoted: 'it''s' # comment
next: value
")))
    (testing "only the key of a line is a key"
      (ok (eq 'syntax-function-name-attribute (attribute-at buffer 1 "system_prompt")))
      (ok (null (attribute-at buffer 1 "You")))
      (ok (null (attribute-at buffer 1 "reviewer")))
      (ok (null (attribute-at buffer 1 "-specific"))))
    (testing "`:' and `#' inside a plain scalar are text"
      (ok (null (attribute-at buffer 2 "example")))
      (ok (null (attribute-at buffer 2 "8080")))
      (ok (null (attribute-at buffer 2 "#b"))))
    (testing "`'' inside a plain scalar does not start a string"
      (ok (null (attribute-at buffer 3 "'t")))
      (ok (eq 'syntax-function-name-attribute (attribute-at buffer 5 "next"))))
    (testing "single-quoted scalars and comments"
      (ok (eq 'syntax-string-attribute (attribute-at buffer 4 "it''s")))
      (ok (eq 'syntax-comment-attribute (attribute-at buffer 4 "# comment"))))))

(deftest plain-keys-with-internal-and-trailing-whitespace
  (let ((buffer (make-scanned-buffer
                 "two words    : value
foo:bar: value
- nested key   : >-
    body: text
tail: true
space :part: value
")))
    (unwind-protect
         (progn
           (ok (eq 'syntax-function-name-attribute (attribute-at buffer 1 "words")))
           (ok (null (attribute-at buffer 1 "    :")))
           (ok (null (attribute-at buffer 1 "value")))
           (ok (eq 'syntax-function-name-attribute (attribute-at buffer 2 "foo:bar")))
           (ok (eq 'syntax-function-name-attribute (attribute-at buffer 3 "nested key")))
           (ok (eq 'syntax-string-attribute (attribute-at buffer 4 "body")))
           (ok (eq 'syntax-function-name-attribute (attribute-at buffer 5 "tail")))
           (ok (eq 'syntax-function-name-attribute (attribute-at buffer 6 "space :part")))
           (ok (eq 'syntax-function-name-attribute (attribute-at buffer 6 ":part"))))
      (delete-buffer buffer))))

#+sbcl
(deftest a-long-whitespace-run-without-a-separator-finishes
  ;; The old key and block-scalar rules take quadratic time on this line.
  ;; Use a generous hang guard, not a close timing comparison: the fixed
  ;; scanner takes well below a second even for 100,000 spaces.
  (ok (handler-case
          (sb-ext:with-timeout 5
            (let ((buffer (make-scanned-buffer
                           (concatenate 'string "a"
                                        (make-string 100000 :initial-element #\Space)
                                        "x"))))
              (unwind-protect
                   (null (attribute-at buffer 1 "x"))
                (delete-buffer buffer))))
        (sb-ext:timeout () nil))
      "a long plain scalar is scanned without a quadratic pause"))
