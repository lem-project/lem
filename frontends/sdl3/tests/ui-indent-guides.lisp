(defpackage :lem-sdl3/tests/ui-indent-guides
  (:use :cl :rove)
  (:local-nicknames (:guides :lem-sdl3/ui-indent-guides)))
(in-package :lem-sdl3/tests/ui-indent-guides)

(deftest guides-at-each-level-of-indentation
  (ok (equal '(() (0 2) (0 2 4 6) ()) (guides:guide-columns '(0 4 7 0) 2))
      "a guide every indent-size columns before the row's text")
  (ok (equal '((0) (0) (0 2)) (guides:guide-columns '(2 nil 4) 2))
      "a blank row runs on the guides of the shallower row around it")
  (ok (equal '(() ()) (guides:guide-columns '(nil nil) 2))
      "rows that are all blank have none")
  (ok (equal '((0 2) () (0 2)) (guides:guide-columns '(4 4 4) 2 '(nil t nil)))
      "a row wrapped from the one above has none, its text starting at the edge"))

(deftest guides-only-in-code-and-files
  (let ((code (lem:make-buffer "*indent-guides-code*" :temporary t))
        (dashboard (lem:make-buffer "*indent-guides-dashboard*" :temporary t)))
    (lem:change-buffer-mode code 'lem/language-mode:language-mode)
    (lem:change-buffer-mode dashboard 'lem-dashboard::dashboard-mode)
    (ok (guides:guides-buffer-p code)
        "a buffer in a language mode has guides")
    (ng (guides:guides-buffer-p dashboard)
        "the dashboard, which pads its lines to center them, has none")))
