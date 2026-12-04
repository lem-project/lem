(defsystem "lem-dashboard"
  :depends-on (:lem/core
               :lem-tutor
               ;; the default dashboard opens a Lisp scratch buffer
               :lem-lisp-mode)
  :serial t
  :components ((:file "lem-dashboard")
               (:file "dashboard-items")
               (:file "default-dashboard")))
