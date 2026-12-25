(defsystem "lem-dashboard"
  :depends-on ("lem/core"
               "lem-tutor"
               ;; the default dashboard opens a Lisp scratch buffer
               "lem-lisp-mode")
  :serial t
  :components ((:file "lem-dashboard")
               (:file "dashboard-items")
               (:file "default-dashboard"))
  :in-order-to ((test-op (test-op "lem-dashboard/tests"))))

(defsystem "lem-dashboard/tests"
  :depends-on ("lem-dashboard" "lem-fake-interface" "rove")
  :components ((:file "tests/main"))
  :perform (test-op (op c) (symbol-call :rove '#:run c)))
