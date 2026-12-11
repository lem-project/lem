(defpackage :lem-sdl3/tests/ui-panes
  (:use :cl :rove)
  (:local-nicknames (:panes :lem-sdl3/ui-panes)))
(in-package :lem-sdl3/tests/ui-panes)

(deftest the-header-takes-whole-rows
  (multiple-value-bind (rows tabs toolbar) (panes:header-heights t t 2 40)
    (ok (= 4 rows) "132 pixels take four rows of 40")
    (ok (= 68 tabs) "the tab row keeps its height")
    (ok (= 92 toolbar) "the toolbar takes the rest of the rows"))
  (multiple-value-bind (rows tabs toolbar) (panes:header-heights t nil 1 20)
    (ok (= 2 rows))
    (ok (= 40 tabs) "the tab row takes them all without the toolbar")
    (ok (= 0 toolbar)))
  (ok (= 0 (panes:header-heights nil nil 2 40)) "no rows for nothing shown"))
