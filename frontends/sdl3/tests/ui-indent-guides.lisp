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
