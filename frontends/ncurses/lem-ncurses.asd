(defsystem "lem-ncurses"
  :depends-on ("cffi"
               "cl-charms"
               "cl-setlocale"
               "lem/core"
               (:feature (:not :lem-minimal-build) "lem/extensions"))
  :serial t
  :components (#+pdcurses(:file "cl-charms-pdcurseswin32")
               (:file "config")
               (:file "term")
               (:file "clipboard")
               (:file "style")
               (:file "key")
               (:file "attribute")
               (:file "drawing-object")
               (:file "view")
               (:file "render")
               (:file "input")
               (:file "mainloop")
               (:file "ncurses"))
  :in-order-to ((test-op (test-op "lem-ncurses/tests"))))

(defsystem "lem-ncurses/tests"
  :depends-on ("lem-ncurses" "rove")
  :components ((:module "tests"
                :components ((:file "input"))))
  :perform (test-op (op c) (symbol-call :rove '#:run c)))
