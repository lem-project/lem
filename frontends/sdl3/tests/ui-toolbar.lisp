(defpackage :lem-sdl3/tests/ui-toolbar
  (:use :cl :rove)
  (:local-nicknames (:toolbar :lem-sdl3/ui-toolbar)
                    (:ui :lem-sdl3/ui-layout)))
(in-package :lem-sdl3/tests/ui-toolbar)

(deftest colours-mix-between-the-theme-s
  (let ((color (toolbar::mix (lem:make-color 0 0 0) (lem:make-color 200 100 50) 0.5)))
    (ok (equal (list (lem:color-red color) (lem:color-green color) (lem:color-blue color))
               '(100 50 25)))))

(deftest the-toolbar-comes-and-goes
  (let ((lem-sdl3/chrome::*surfaces* '())
        (toolbar::*toolbar* nil))
    (toolbar:show-toolbar)
    (ok (toolbar:toolbar-shown-p))
    (ok (= 2 (length lem-sdl3/chrome::*surfaces*)) "as a bar and its tooltips' overlay")
    (toolbar:show-toolbar)
    (ok (= 2 (length lem-sdl3/chrome::*surfaces*)) "once")
    (toolbar:hide-toolbar)
    (ok (not (toolbar:toolbar-shown-p)))
    (ok (null lem-sdl3/chrome::*surfaces*))))

(deftest the-toolbar-s-commands-exist
  (dolist (item toolbar:*toolbar-items*)
    (unless (eq item :separator)
      (ok (fboundp (third item)) (format nil "~A runs a command" (second item))))))

(defun measure (string font)
  (declare (ignore font))
  (values (* 10 (length string)) 20))

(defun laid-out-toolbar ()
  "A toolbar laid out 1000 pixels wide, with the Open button at 6-30."
  (let ((toolbar (make-instance 'toolbar::toolbar
                                :size 32
                                :build (lambda (surface width height scale)
                                         (declare (ignore width height))
                                         (ui:element
                                          :children
                                          (loop :for item :in toolbar:*toolbar-items*
                                                :unless (eq item :separator)
                                                  :collect (toolbar::toolbar-button
                                                            surface item scale
                                                            (list :text "white" :muted "gray"))))))))
    (lem-sdl3/ui-surface:lay-out-surface toolbar 1000 32 1 #'measure)
    toolbar))

(defun mouse (toolbar kind x &optional button)
  (lem-sdl3/chrome:surface-mouse-event toolbar kind x 10 button))

(defun tooltip-label (toolbar)
  (second (toolbar::toolbar-tooltip toolbar)))

(deftest a-tooltip-names-the-button-under-the-pointer
  (let ((toolbar::*tooltip-delay* 0)
        (toolbar (laid-out-toolbar)))
    (mouse toolbar :motion 10)
    (ok (equal (tooltip-label toolbar) "Open"))
    (mouse toolbar :motion 30)
    (ok (equal (tooltip-label toolbar) "Save") "and follows it along the row")
    (mouse toolbar :down 30 :button-1)
    (ok (null (toolbar::toolbar-tooltip toolbar)) "a press hides it")
    (mouse toolbar :motion 31 :button-1)
    (ok (null (toolbar::toolbar-tooltip toolbar)) "and so does a drag")
    (mouse toolbar :motion 50 :button-1)
    (mouse toolbar :up 50 :button-1)
    (ok (equal (tooltip-label toolbar) "Undo") "until the button is let go elsewhere")
    (mouse toolbar :leave nil)
    (ok (null (toolbar::toolbar-tooltip toolbar)) "and it goes when the pointer leaves")))
