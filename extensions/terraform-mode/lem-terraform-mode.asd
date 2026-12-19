(defsystem "lem-terraform-mode"
  :depends-on ("lem/core" "lem-lsp-mode")
  :serial t
  :components ((:file "indent")
               (:file "terraform-mode")
               (:file "lsp-config")))
