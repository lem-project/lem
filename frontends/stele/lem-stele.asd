;;; Lem's frontend drawn by Clairn (https://github.com/cxxxr/clairn) in a
;;; window of Stele, Clairn's GUI framework.  ASDF must find Clairn's
;;; systems (clairn.asd and stele.asd in a checkout of Clairn): see
;;; README.md, and scripts/build-stele.lisp, which looks in $CLAIRN or
;;; ~/src/clairn/.

(defsystem "lem-stele"
  :description "Lem drawn by Clairn, in a window of Stele."
  :depends-on ("lem/core"
               (:feature (:not :lem-minimal-build) "lem/extensions")
               "clairn/stele"
               "clairn/native-element"
               (:feature (:not :lem-minimal-build) "lem-markdown-mode")
               (:feature (:not :lem-minimal-build) "lem-dashboard")
               "alexandria"
               "bordeaux-threads"
               "cl-ppcre"
               "dexador"
               "trivial-main-thread")
  :serial t
  :components ((:file "keyboard")
               (:file "cursor-blink")
               ;; Lem's icons and their fonts: the table of the SDL3
               ;; frontend, whose font files the screen uses too
               (:file "icon" :pathname "../sdl3/icon")
               (:file "view")
               (:file "screen")
               (:file "stele")
               ;; Markdown drawn as it reads (needs lem-markdown-mode)
               (:file "markdown" :if-feature (:not :lem-minimal-build))
               ;; the image of the dashboard's splash (needs lem-dashboard)
               (:file "dashboard" :if-feature (:not :lem-minimal-build)))
  :in-order-to ((test-op (test-op "lem-stele/tests"))))

(defsystem "lem-stele/tests"
  :depends-on ("lem-stele"
               "lem-fake-interface"
               "rove")
  :components ((:module "tests"
                :components ((:file "keyboard")
                             (:file "view")
                             (:file "screen")
                             (:file "markdown" :if-feature (:not :lem-minimal-build)))))
  :perform (test-op (op c) (symbol-call :rove '#:run c)))
