(defpackage :lem-sdl3/tests/ui-titlebar
  (:use :cl :rove)
  (:local-nicknames (:titlebar :lem-sdl3/ui-titlebar)
                    (:toolbar :lem-sdl3/ui-toolbar)))
(in-package :lem-sdl3/tests/ui-titlebar)

(deftest the-title-bar-is-above-the-toolbar
  (let ((lem-sdl3/chrome::*surfaces* '())
        (titlebar::*titlebar* nil)
        (toolbar::*toolbar* nil))
    (toolbar:show-toolbar)
    (titlebar:show-titlebar)
    (ok (eq titlebar::*titlebar* (first lem-sdl3/chrome::*surfaces*))
        "outermost, though it came second")
    (titlebar:hide-titlebar)
    (toolbar:hide-toolbar)
    (ok (null lem-sdl3/chrome::*surfaces*))))
