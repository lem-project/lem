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
