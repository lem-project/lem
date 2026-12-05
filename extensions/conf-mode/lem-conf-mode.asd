(defsystem "lem-conf-mode"
  :depends-on ("lem/core")
  :serial t
  :components ((:file "conf-mode"))
  :in-order-to ((test-op (test-op "lem-conf-mode/tests"))))

(defsystem "lem-conf-mode/tests"
  :depends-on ("lem-conf-mode" "rove")
  :components ((:module "tests"
                :components ((:file "main"))))
  :perform (test-op (op c) (symbol-call :rove '#:run c)))
