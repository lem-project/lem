(defpackage :lem-sdl3/tests/ui-statusbar
  (:use :cl :rove)
  (:local-nicknames (:statusbar :lem-sdl3/ui-statusbar)))
(in-package :lem-sdl3/tests/ui-statusbar)

(deftest the-status-bar-comes-and-goes
  (let ((lem-sdl3/chrome::*surfaces* '())
        (statusbar::*statusbar* nil))
    (statusbar:show-statusbar)
    (ok (statusbar:statusbar-shown-p))
    (ok (eq :bottom (lem-sdl3/chrome:surface-side (first lem-sdl3/chrome::*surfaces*))))
    (statusbar:hide-statusbar)
    (ok (null lem-sdl3/chrome::*surfaces*))))

(deftest encodings-are-named-as-zed-names-them
  (ok (equal "UTF-8" (statusbar::encoding-name (lem/buffer/encodings:encoding :utf-8 :lf)))))

(deftest the-status-bar-s-items-are-functions
  (loop :for (side function) :in statusbar:*statusbar-items*
        :do (ok (member side '(:left :right)))
            (ok (fboundp function) (format nil "~A" function))))

(defun two-items (&rest arguments)
  (declare (ignore arguments))
  (list (lem-sdl3/ui-layout:element) (lem-sdl3/ui-layout:element)))

(defun no-item (&rest arguments)
  (declare (ignore arguments))
  nil)

(defun one-item (&rest arguments)
  (declare (ignore arguments))
  (lem-sdl3/ui-layout:element))

(deftest an-item-may-give-several-elements
  (let ((statusbar:*statusbar-items* '((:left two-items) (:left no-item) (:left one-item))))
    (ok (= 3 (length (statusbar::side-items :left nil nil 1))))))
