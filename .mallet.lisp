;;; Configuration of mallet (https://github.com/cxxxr/mallet), the linter
;;; that `make mallet` and CI run.
;;;
;;; Lem starts from mallet's :default preset with every rule disabled that
;;; the code base still violates.  To enable one of them, remove its line
;;; below and fix what `make mallet` then lists (`make mallet
;;; MALLET='mallet --fix'` fixes trailing-whitespace, missing-final-newline,
;;; unused-local-nicknames and unused-imported-symbols).  `--none` or
;;; `--enable` on the command line do not show them: `--none` drops this
;;; file, :ignore included, and a rule disabled here stays disabled.  The
;;; counts are those of mallet 0.9.3 on MALLET_TARGETS of the Makefile.

(:mallet-config
 (:extends :default)
 ;; Inputs of the indentation and syntax tests, not code of Lem.
 (:ignore "tests/sample-code/**")
 (:disable :trailing-whitespace)     ; 221 violations
 (:disable :no-tabs)                 ; 165 violations
 (:disable :needless-let*)           ; 156 violations
 (:disable :no-ignore-errors)        ; 146 violations
 (:disable :unused-imported-symbols) ; 81 violations
 (:disable :unused-variables)        ; 34 violations
 (:disable :asdf-component-strings)  ; 30 violations
 (:disable :missing-else)            ; 19 violations
 (:disable :missing-final-newline)   ; 19 violations
 (:disable :no-eval)                 ; 13 violations
 (:disable :unused-local-nicknames)) ; 12 violations
