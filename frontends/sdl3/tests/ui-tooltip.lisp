(defpackage :lem-sdl3/tests/ui-tooltip
  (:use :cl :rove)
  (:local-nicknames (:tooltip :lem-sdl3/ui-tooltip)
                    (:ui :lem-sdl3/ui-layout)
                    (:ui-surface :lem-sdl3/ui-surface)))
(in-package :lem-sdl3/tests/ui-tooltip)

(defclass bar (tooltip:tooltip-surface) ())

(defmethod tooltip:element-tooltip ((bar bar) id)
  (values (string-capitalize id) "C-x"))

(defun measure (string font)
  (declare (ignore font))
  (values (* 10 (length string)) 20))

(defun laid-out-bar ()
  "A bar with the elements :OPEN at 0-20, :SAVE at 20-40 and :UNDO at 40-60."
  (let ((bar (make-instance 'bar
                            :side :top :size 20
                            :build (lambda (surface width height scale)
                                     (declare (ignore surface width height scale))
                                     (ui:element
                                      :children (loop :for id :in '(:open :save :undo)
                                                      :collect (ui:element :id id :width 20
                                                                           :height 20)))))))
    (ui-surface:lay-out-surface bar 1000 20 1 #'measure)
    bar))

(defun mouse (bar kind x &optional button)
  (lem-sdl3/chrome:surface-mouse-event bar kind x 10 button))

(defun tooltip-text ()
  (third (tooltip:current-tooltip)))

(deftest a-tooltip-names-the-element-under-the-pointer
  (let ((tooltip:*tooltip-delay* 0)
        (lem-sdl3/ui-tooltip::*tooltip* nil)
        (lem-sdl3/ui-tooltip::*pending* nil)
        (bar (laid-out-bar)))
    (mouse bar :motion 10)
    (ok (equal (tooltip-text) "Open"))
    (ok (equal (fourth (tooltip:current-tooltip)) "C-x") "with its key")
    (mouse bar :motion 30)
    (ok (equal (tooltip-text) "Save") "and follows it along the row")
    (mouse bar :down 30 :button-1)
    (ok (null (tooltip:current-tooltip)) "a press hides it")
    (mouse bar :motion 31 :button-1)
    (ok (null (tooltip:current-tooltip)) "and so does a drag")
    (mouse bar :motion 50 :button-1)
    (mouse bar :up 50 :button-1)
    (ok (equal (tooltip-text) "Undo") "until the button is let go elsewhere")
    (mouse bar :leave nil)
    (ok (null (tooltip:current-tooltip)) "and it goes when the pointer leaves")))
