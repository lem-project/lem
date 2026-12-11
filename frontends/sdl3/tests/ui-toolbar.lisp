(defpackage :lem-sdl3/tests/ui-toolbar
  (:use :cl :rove)
  (:local-nicknames (:toolbar :lem-sdl3/ui-toolbar)))
(in-package :lem-sdl3/tests/ui-toolbar)

(deftest colours-mix-between-the-theme-s
  (let ((color (lem-sdl3/ui-theme:mix (lem:make-color 0 0 0) (lem:make-color 200 100 50) 0.5)))
    (ok (equal (list (lem:color-red color) (lem:color-green color) (lem:color-blue color))
               '(100 50 25)))))

(deftest the-toolbar-comes-and-goes
  (let ((lem-sdl3/chrome::*surfaces* '())
        (toolbar::*toolbar* nil))
    (toolbar:show-toolbar)
    (ok (toolbar:toolbar-shown-p))
    (ok (= 1 (length lem-sdl3/chrome::*surfaces*)) "as one chrome surface")
    (toolbar:show-toolbar)
    (ok (= 1 (length lem-sdl3/chrome::*surfaces*)) "once")
    (toolbar:hide-toolbar)
    (ok (not (toolbar:toolbar-shown-p)))
    (ok (null lem-sdl3/chrome::*surfaces*))))

(deftest the-toolbar-s-commands-exist
  (dolist (item toolbar:*toolbar-items*)
    (unless (eq item :separator)
      (ok (fboundp (third item)) (format nil "~A runs a command" (second item))))))

