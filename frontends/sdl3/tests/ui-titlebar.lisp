(defpackage :lem-sdl3/tests/ui-titlebar
  (:use :cl :rove)
  (:local-nicknames (:chrome :lem-sdl3/chrome)
                    (:titlebar :lem-sdl3/ui-titlebar)))
(in-package :lem-sdl3/tests/ui-titlebar)

(deftest the-title-bar-is-above-the-other-top-surfaces
  (let ((lem-sdl3/chrome::*surfaces* '())
        (titlebar::*titlebar* nil)
        (other (make-instance 'chrome:surface :side :top :size 32 :order -10)))
    (chrome:register-surface other)
    (titlebar:show-titlebar)
    (ok (eq titlebar::*titlebar* (first lem-sdl3/chrome::*surfaces*))
        "outermost, though it came second")
    (titlebar:hide-titlebar)
    (chrome:unregister-surface other)
    (ok (null lem-sdl3/chrome::*surfaces*))))
