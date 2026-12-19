(defpackage :lem-sdl3/tests/ui-titlebar
  (:use :cl :rove)
  (:local-nicknames (:chrome :lem-sdl3/chrome)
                    (:titlebar :lem-sdl3/ui-titlebar)
                    (:darwin-titlebar :lem-darwin/titlebar)))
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

(deftest a-double-click-is-on-the-bar-only-if-neither-press-hit-a-button
  (let ((titlebar (make-instance
                   'titlebar::titlebar
                   :size 20
                   :build (lambda (surface width height scale)
                            (declare (ignore surface width height scale))
                            (lem-sdl3/ui-layout:element
                             :children (list (lem-sdl3/ui-layout:element
                                              :id :project :width 40 :height 20)))))))
    (lem-sdl3/ui-surface:lay-out-surface titlebar 400 20 1
                                         (lambda (string font)
                                           (declare (ignore font))
                                           (values (* 10 (length string)) 20)))
    (ok (titlebar::double-click-on-bar-p titlebar '(100 10) '(102 10)))
    (ok (titlebar::double-click-on-bar-p titlebar nil '(100 10))
        "nor the first, when it was not seen")
    (ok (not (titlebar::double-click-on-bar-p titlebar '(38 10) '(44 10)))
        "not a click on a button then beside it")
    (ok (not (titlebar::double-click-on-bar-p titlebar '(44 10) '(38 10)))
        "nor one beside it then on it")))

(deftest a-double-click-does-what-the-user-set
  (ok (eq :zoom (darwin-titlebar:double-click-action "Maximize")))
  (ok (eq :zoom (darwin-titlebar:double-click-action "Fill")))
  (ok (eq :minimize (darwin-titlebar:double-click-action "Minimize")))
  (ok (null (darwin-titlebar:double-click-action "None")) "or nothing")
  (ok (eq :zoom (darwin-titlebar:double-click-action nil))
      "zooming, as macOS does, when it is unset"))
