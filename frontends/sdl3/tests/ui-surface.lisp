(defpackage :lem-sdl3/tests/ui-surface
  (:use :cl :rove)
  (:local-nicknames (:ui :lem-sdl3/ui-layout)
                    (:ui-surface :lem-sdl3/ui-surface)))
(in-package :lem-sdl3/tests/ui-surface)

(defun measure (string font)
  (declare (ignore font))
  (values (* 10 (length string)) 20))

(defun make-toolbar (clicks)
  "A surface with buttons :A at 0-40 and :B at 40-80 pixels, which push
their ids onto the list in the cons CLICKS when clicked."
  (let ((surface (make-instance
                  'ui-surface:ui-surface
                  :side :top :size 20
                  :build (lambda (surface width height scale)
                           (declare (ignore surface width height scale))
                           (flet ((button (id)
                                    (ui:element :id id :width 40 :height 20
                                                :on-click (lambda () (push id (car clicks))))))
                             (ui:element :children (list (button :a) (button :b))))))))
    (ui-surface:lay-out-surface surface 400 20 1 #'measure)
    surface))

(defun mouse (surface kind x &optional (button :button-1))
  (lem-sdl3/chrome:surface-mouse-event surface kind x 10 button))

(deftest hover-follows-the-pointer
  (let ((surface (make-toolbar (list '()))))
    (mouse surface :motion 10 nil)
    (ok (ui-surface:hovered-p surface :a))
    (mouse surface :motion 50 nil)
    (ok (ui-surface:hovered-p surface :b))
    (ok (not (ui-surface:hovered-p surface :a)))
    (mouse surface :leave nil nil)
    (ok (not (ui-surface:hovered-p surface :b)) "and leaves with it")))

(deftest a-click-is-a-press-and-release-on-one-element
  (let* ((clicks (list '()))
         (surface (make-toolbar clicks)))
    (mouse surface :down 10)
    (ok (ui-surface:pressed-p surface :a))
    (mouse surface :up 12)
    (ok (equal (car clicks) '(:a)) "clicked")
    (ok (not (ui-surface:pressed-p surface :a)) "and released")
    (mouse surface :down 10)
    (mouse surface :motion 50)
    (ok (not (ui-surface:pressed-p surface :a)) "dragged off, it no longer looks pressed")
    (mouse surface :up 50)
    (ok (equal (car clicks) '(:a)) "and released elsewhere, it is not clicked")
    (mouse surface :down 10 :button-3)
    (mouse surface :up 10 :button-3)
    (ok (equal (car clicks) '(:a)) "the right button does not click")))
