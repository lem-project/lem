(defpackage :lem-sdl3/tests/ui-popups
  (:use :cl :rove)
  (:local-nicknames (:popups :lem-sdl3/ui-popups)))
(in-package :lem-sdl3/tests/ui-popups)

(deftest a-panel-takes-half-a-cell-around-the-text
  (multiple-value-bind (x y width height) (popups:panel-rect 100 200 300 80 10 20 nil)
    (ok (equal '(95 190 310 100) (list x y width height)))))

(deftest a-list-hanging-from-a-prompt-joins-its-panel
  (multiple-value-bind (x y width height) (popups:panel-rect 100 200 300 80 10 20 :drop-curtain)
    (ok (= 95 x))
    (ok (= 180 y) "up over the whole cell between them")
    (ok (= 310 width))
    (ok (= 290 (+ y height)) "and half a cell under the list")))

(deftest the-mouse-over-a-floating-window-is-the-editor-s
  (let ((rects '((10 10 100 50) (300 300 20 20))))
    (ok (popups:inside-any-p rects 10 10))
    (ok (popups:inside-any-p rects 319 319))
    (ng (popups:inside-any-p rects 110 10) "right of the first")
    (ng (popups:inside-any-p rects 200 200))))
