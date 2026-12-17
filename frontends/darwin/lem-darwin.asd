(defsystem "lem-darwin"
  :description "macOS (Cocoa) window integration shared by Lem's GUI frontends."
  :depends-on ("cffi"
               "log4cl"
               (:feature (:and :darwin :arm64) "cl-objc")
               ;; NSRect by value (titlebar); cl-objc depends on it too.
               (:feature (:and :darwin :arm64) "cffi-libffi"))
  :components ((:file "appearance")
               (:file "scroll")
               (:file "layer")
               (:file "fonts")
               (:file "titlebar")))
