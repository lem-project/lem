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

(deftest a-queued-double-click-acts-only-if-the-window-stayed
  ;; The check that titlebar-double-click-on-main-thread makes before the
  ;; queued zoom, with origins as window-origin reads them.
  (ok (darwin-titlebar:window-stayed-p '(514d0 233d0) '(514d0 233d0))
      "the window where it was at the second press")
  (ok (not (darwin-titlebar:window-stayed-p '(514d0 233d0) '(540d0 233d0)))
      "not once it moved, as when macOS applied a drag of it late")
  (ok (not (darwin-titlebar:window-stayed-p '(514d0 233d0) '(514d0 200d0)))
      "in either direction")
  (ok (not (darwin-titlebar:window-stayed-p '(514d0 233d0) nil))
      "nor when the window's origin cannot be read now")
  (ok (darwin-titlebar:window-stayed-p nil '(540d0 233d0))
      "but when it could not be read at the second press, nothing tells"))
