(defpackage :lem-sdl3/sdl3
  (:use :cl)
  (:export :sdl3))
(in-package :lem-sdl3/sdl3)

(defclass sdl3 (lem:implementation)
  ()
  (:default-initargs
   :name :sdl3
   :modeline-per-window (modeline-per-window-p)
   :redraw-after-modifying-floating-window nil
   :support-pixel-positioning t
   :underline-color-support t
   :support-proportional-text t))

(defun modeline-per-window-p ()
  "True unless each window's modeline is merged into the status bar, as in
Zed: the status bar is shown and the :sdl3-modeline config is :merged, its
default.  Read when the implementation is made, at startup."
  (not (and (lem:config :sdl3-statusbar t)
            (eq :merged (lem:config :sdl3-modeline :merged)))))

(pushnew :lem-sdl3 *features*)
