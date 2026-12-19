;;; Configuration of mallet (https://github.com/cxxxr/mallet), the linter
;;; that `make mallet` and CI run.
;;;
;;; Lem starts from mallet's :default preset with every rule disabled that
;;; the code base still violates.  To enable one of them, fix its violations
;;; (`mallet --none --enable RULE <dirs>` lists them; `mallet --fix` fixes
;;; trailing-whitespace, missing-final-newline, unused-local-nicknames and
;;; unused-imported-symbols) and remove its line below.  The counts are those
;;; of mallet 0.9.3 on the directories of MALLET_TARGETS in the Makefile.

(:mallet-config
 (:extends :default)
 (:disable :trailing-whitespace)     ; 221 violations
 (:disable :no-tabs)                 ; 165 violations
 (:disable :needless-let*)           ; 156 violations
 (:disable :no-ignore-errors)        ; 146 violations
 (:disable :unused-imported-symbols) ; 81 violations
 (:disable :unused-variables)        ; 35 violations
 (:disable :asdf-component-strings)  ; 30 violations
 (:disable :missing-else)            ; 19 violations
 (:disable :missing-final-newline)   ; 19 violations
 (:disable :no-eval)                 ; 13 violations
 (:disable :unused-local-nicknames)  ; 12 violations
 (:disable :unused-local-functions)) ; 1 violation
