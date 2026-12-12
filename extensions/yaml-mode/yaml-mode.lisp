(defpackage :lem-yaml-mode
  (:use :cl :lem :lem/language-mode :lem/language-mode-tools)
  (:export :*yaml-mode-hook*
           :*yaml-syntax-table*
           :yaml-mode))
(in-package :lem-yaml-mode)

#| link: https://yaml.org/spec/1.2/spec.html |#

(defun tokens (boundary strings)
  (let ((alternation
         `(:alternation ,@(sort (copy-list strings) #'> :key #'length))))
    (if boundary
        `(:sequence ,boundary ,alternation ,boundary)
        alternation)))

;; The scanner of tmlanguage matches `^' at the position where it resumes
;; scanning, not only at the start of the line.  A line is scanned from its
;; start, so a rule starting with `^' matches there first; the rules below are
;; written so that matching again after an earlier match on the line does no
;; harm in valid YAML.

(defun key-regex ()
  "Return the regex of a plain mapping key, without its `:'."
  ;; Whitespace belongs to the key only when another key character follows.
  ;; Otherwise the body and the rule's trailing \\s* can divide the same run
  ;; of spaces in quadratically many ways when no separator follows it.
  "(?:[^\\s#'\"\\[\\]{},:?-]|[:?-]\\S)(?:[^:#\\s]|\\s+(?=(?:[^\\s:#]|:\\S))|:\\S)*?")

(defun make-tm-key-match ()
  "Return the rule of a mapping key at the start of a line, after its `-' entries."
  (make-tm-match (format nil "^\\s*((?:-\\s+)*)(~A)\\s*(:)(?=\\s|$)" (key-regex))
                 :captures (vector nil
                                   'syntax-builtin-attribute
                                   'syntax-function-name-attribute
                                   'syntax-builtin-attribute)))

(defun make-tm-line-patterns (&rest extra-patterns)
  "Return the rules of the tokens of a line, with EXTRA-PATTERNS first."
  (apply #'make-tm-patterns
         (append extra-patterns
                 (list
                  ;; `#' starts a comment only at the start of a line or after a space.
                  (make-tm-region "(?<!\\S)#" "$" :name 'syntax-comment-attribute)
                  (make-tm-string-region "\"")
                  ;; `'' in a plain scalar (don't) is not a quote, and `''' is the
                  ;; escape of `'' in a single-quoted scalar.
                  (make-tm-region "(?<![^\\s\\[{,])'" "'"
                                  :name 'syntax-string-attribute
                                  :patterns (make-tm-patterns (make-tm-match "''")))
                  (make-tm-key-match)
                  (make-tm-match "[-?:](?=\\s|$)|[,\\[\\]{}]"
                                 :name 'syntax-builtin-attribute)
                  (make-tm-match (tokens :word-boundary '("true" "false"))
                                 :name 'syntax-keyword-attribute)))))

(defun make-tm-block-scalar-region (prefix end)
  "Return the rule of a literal (`|') or folded (`>') block scalar.
It begins at a line of PREFIX and the indicator, and ends before the line that
END matches: END refers to the groups of PREFIX."
  (make-tm-region (format nil "^~A[|>][-+1-9]*\\s*(?:#.*)?$" prefix)
                  end
                  :name 'syntax-string-attribute
                  :begin-captures (vector
                                   (make-tm-line-patterns
                                    (make-tm-match "[|>][-+1-9]*(?=\\s*(?:#.*)?$)"
                                                   :name 'syntax-builtin-attribute)))))

(defun make-tm-block-scalar-regions ()
  "Return the rules of the block scalars.
A block scalar ends before the first line that is not blank and is not
indented more than its parent: the key of the indicator's line, or the line
when it has no key after a `-'.  Other block scalars (`- - |', an indicator
alone on its line, whose parent is above it) are not recognized: their lines
are highlighted as YAML."
  (list
   ;; `- key: |': the parent is the mapping that starts at the key, so the
   ;; key's column is the indentation, the `-' and the spaces after it.
   (make-tm-block-scalar-region (format nil "(\\s*)-(\\s+)~A\\s*:\\s+" (key-regex))
                                "^(?!\\1\\s\\2\\s)(?!\\s*$)")
   ;; `key: |' and `- |'.
   (make-tm-block-scalar-region (format nil "(\\s*)(?:-\\s+|~A\\s*:\\s+)" (key-regex))
                                "^(?!\\1\\s)(?!\\s*$)")))

(defun make-tmlanguage-yaml ()
  (make-tmlanguage
   :patterns (apply #'make-tm-line-patterns (make-tm-block-scalar-regions))))

(defvar *yaml-syntax-table*
  (let ((table (make-syntax-table
                :symbol-chars '(#\-)
                :string-quote-chars '(#\" #\')))
        (tmlanguage (make-tmlanguage-yaml)))
    (set-syntax-parser table tmlanguage)
    table))

(defun tree-sitter-query-path ()
  "Return the path to the tree-sitter highlight query for YAML."
  (asdf:system-relative-pathname :lem-yaml-mode "tree-sitter/highlights.scm"))

(define-major-mode yaml-mode language-mode
    (:name "Yaml"
     :keymap *yaml-mode-keymap*
     :syntax-table *yaml-syntax-table*
     :mode-hook *yaml-mode-hook*)
  (lem-tree-sitter:enable-tree-sitter-for-mode
   *yaml-syntax-table* "yaml" (tree-sitter-query-path))
  (setf (variable-value 'enable-syntax-highlight) t
        (variable-value 'indent-tabs-mode) nil
        (variable-value 'tab-width) 2
        (variable-value 'calc-indent-function) 'yaml-calc-indent
        (variable-value 'line-comment) "#"))

(defun yaml-calc-indent (point)
  (with-point ((point point))
    (let ((tab-width (variable-value 'tab-width :default point))
          (column (point-column point)))
      (+ column (- tab-width (rem column tab-width))))))

(define-file-type ("yaml" "yml") yaml-mode)
