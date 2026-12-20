(defpackage :lem-sdl3/tests/chrome
  (:use :cl :rove)
  (:local-nicknames (:chrome :lem-sdl3/chrome)
                    (:display :lem-sdl3/display)))
(in-package :lem-sdl3/tests/chrome)

(defclass stub-display ()
  ((width :initarg :width :initform 1000 :reader display:display-width)
   (height :initarg :height :initform 800 :reader display:display-height)
   (scale :initarg :scale :initform '(1 1) :reader display:display-scale)
   (insets :initform (list 0 0 0 0) :accessor display:display-insets))
  (:documentation "A stub display with a pixel size and a scale."))

(defun surface (side size)
  (make-instance 'chrome:surface :side side :size size
                                 :render-function (constantly nil)))

(defun rects (surfaces display)
  "SURFACES' rectangles on DISPLAY, without the surfaces."
  (mapcar #'rest (chrome:surface-rects surfaces display)))

(deftest insets-add-up-each-edge
  (let ((display (make-instance 'stub-display)))
    (ok (equal (chrome:compute-insets '() display) '(0 0 0 0)) "no chrome")
    (ok (equal (chrome:compute-insets (list (surface :top 30) (surface :top 10)
                                            (surface :left 40))
                                      display)
               '(40 0 0 40)))))

(deftest insets-follow-the-scale
  (let ((display (make-instance 'stub-display :scale '(2 2))))
    (ok (equal (chrome:compute-insets (list (surface :top 30) (surface :right 25)) display)
               '(60 50 0 0))
        "sizes are in window coordinates")))

(deftest surfaces-stack-from-the-edge-inwards
  (let ((display (make-instance 'stub-display)))
    (ok (equal (rects (list (surface :top 30) (surface :top 10)) display)
               '((0 0 1000 30) (0 30 1000 10)))
        "the first registered is outermost")
    (ok (equal (rects (list (surface :bottom 20) (surface :right 50)) display)
               '((0 780 1000 20) (950 0 50 780)))
        "side bands fill the height left between the top and bottom ones")
    (ok (equal (rects (list (surface :top 30) (surface :left 40) (surface :bottom 20)) display)
               '((0 0 1000 30) (0 30 40 750) (0 780 1000 20))))))

(deftest a-press-on-chrome-is-chrome-s-until-released
  (let* ((display (make-instance 'stub-display))
         (chrome::*surfaces* (list (surface :top 30)))
         (chrome::*captured-surface* nil)
         (chrome::*hovered-surface* nil))
    (ok (not (chrome:chrome-mouse-event display :motion 100 300 nil))
        "the mouse over the editor is the editor's")
    (ok (chrome:chrome-mouse-event display :motion 100 10 nil)
        "the mouse over chrome is chrome's")
    (ok (chrome:chrome-mouse-event display :down 100 10 :button-1))
    (ok (chrome:chrome-mouse-event display :motion 100 300 :button-1)
        "dragging out of chrome stays chrome's")
    (ok (chrome:chrome-mouse-event display :up 100 300 :button-1)
        "and so does the release")
    (ok (not (chrome:chrome-mouse-event display :motion 100 300 nil))
        "after which the editor has the mouse again")))

(deftest a-press-on-the-editor-stays-the-editor-s
  (let* ((display (make-instance 'stub-display))
         (chrome::*surfaces* (list (surface :top 30)))
         (chrome::*captured-surface* nil)
         (chrome::*hovered-surface* nil))
    (ok (not (chrome:chrome-mouse-event display :down 100 300 :button-1)))
    (ok (not (chrome:chrome-mouse-event display :motion 100 10 :button-1))
        "dragging over chrome")
    (ok (not (chrome:chrome-mouse-event display :up 100 10 :button-1))
        "releasing over chrome")))

(deftest overlays-cover-everything-on-top
  (let* ((display (make-instance 'stub-display))
         (bar (surface :top 30))
         (overlay (surface :overlay 0))
         (chrome::*surfaces* (list overlay bar))
         (chrome::*captured-surface* nil)
         (chrome::*hovered-surface* nil))
    (ok (equal (chrome:compute-insets chrome::*surfaces* display) '(30 0 0 0))
        "an overlay takes no room")
    (ok (equal (rects chrome::*surfaces* display) '((0 0 1000 30) (0 0 1000 800)))
        "and is drawn after the edges, over the whole display")
    (ok (eq overlay (chrome::surface-at display 10 10)) "the mouse finds it first")
    (ok (chrome:chrome-mouse-event display :motion 100 300 :button-1)
        "and it takes even a drag that began on the editor")))

(deftest the-mouse-passes-through-some-surfaces
  (let* ((display (make-instance 'stub-display))
         (bar (surface :top 30))
         (tooltip (make-instance 'chrome:surface :side :overlay :hit-test-p nil))
         (chrome::*surfaces* (list bar tooltip)))
    (ok (eq bar (chrome::surface-at display 10 10)) "to the surface under it")
    (ok (null (chrome::surface-at display 10 300)) "or to the editor")))

(defclass editor-patch (chrome:surface) ()
  (:default-initargs :side :overlay :order 60)
  (:documentation "An overlay that gives the points left of x 100 to the
editor, as the floating windows' layer does over a popup."))

(defmethod chrome:surface-hit-p ((surface editor-patch) x y)
  (declare (ignore y))
  (and (< x 100) :editor))

(deftest a-surface-may-give-the-mouse-to-the-editor
  (let* ((display (make-instance 'stub-display))
         (scrollbar (make-instance 'chrome:surface :side :overlay :order 50))
         (patch (make-instance 'editor-patch))
         (chrome::*surfaces* (list scrollbar patch)))
    (ok (null (chrome::surface-at display 10 10))
        "over the patch, the editor gets it, not the surface under it")
    (ok (eq scrollbar (chrome::surface-at display 500 10))
        "elsewhere, the surface under it does")))

(deftest surfaces-keep-their-order-on-an-edge
  (let* ((title (make-instance 'chrome:surface :side :top :size 10 :order -20))
         (bar (make-instance 'chrome:surface :side :top :size 20 :order -10))
         (chrome::*surfaces* '()))
    (chrome:register-surface bar)
    (chrome:register-surface title)
    (ok (equal (rects chrome::*surfaces* (make-instance 'stub-display))
               '((0 0 1000 10) (0 10 1000 20)))
        "the lower order outermost, whatever order they came in")
    (ok (chrome:surface-registered-p title))))

(deftest inner-bands-lie-between-the-side-bands
  (let* ((title (make-instance 'chrome:surface :side :top :size 10 :order -30))
         (tabs (make-instance 'chrome:surface :side :top :size 20 :order -20 :inner t))
         (dock (make-instance 'chrome:surface :side :left :size 100))
         (status (make-instance 'chrome:surface :side :bottom :size 30))
         (surfaces (list title tabs dock status)))
    (ok (equal (rects surfaces (make-instance 'stub-display))
               '((0 0 1000 10) (100 10 900 20) (0 10 100 760) (0 770 1000 30)))
        "the dock reaches up to the title bar, the tabs are over the editor alone")
    (ok (equal (chrome:compute-insets surfaces (make-instance 'stub-display)) '(30 0 30 100))
        "and the editor is inside them all")))

(defclass double-click-recorder (chrome:surface)
  ((double-clicks :initform '()
                  :accessor recorder-double-clicks
                  :documentation "The double-clicks on the surface, as lists
of the presses' (X Y) and the window's origin, last first."))
  (:default-initargs :side :top :size 30 :render-function (constantly nil))
  (:documentation "A surface that keeps the points it is double-clicked at."))

(defmethod chrome:surface-double-click ((surface double-click-recorder) first second window-origin)
  (push (list first second window-origin) (recorder-double-clicks surface)))

(defun run-queued-events ()
  "Run what chrome sent to the editor thread."
  (loop :while (plusp (lem:event-queue-length))
        :do (lem:receive-event 0)))

(defun double-click-harness ()
  "Return a stub display and a double-click-recorder registered on it."
  (let ((recorder (make-instance 'double-click-recorder)))
    (setf chrome::*surfaces* (list recorder)
          chrome::*captured-surface* nil
          chrome::*hovered-surface* nil)
    (run-queued-events)
    (values (make-instance 'stub-display) recorder)))

(defun mouse (display kind x &key (y 10) (button :button-1) (clicks 1) (window-origin '(0 0)))
  "Give DISPLAY's chrome the mouse event KIND at X, Y, the window being at
WINDOW-ORIGIN, and run what it sent to the editor thread."
  (chrome:chrome-mouse-event display kind x y button
                             :clicks clicks :window-origin window-origin)
  (run-queued-events))

(defun click (display x &key (clicks 1) (window-origin '(0 0)))
  "Press and release the left button at X, 10 on DISPLAY's chrome, the
window being at WINDOW-ORIGIN."
  (mouse display :down x :clicks clicks :window-origin window-origin)
  (mouse display :up x :window-origin window-origin))

(deftest the-second-press-in-a-row-is-a-double-click
  (let ((chrome::*surfaces* '())
        (chrome::*captured-surface* nil)
        (chrome::*hovered-surface* nil))
    (multiple-value-bind (display recorder) (double-click-harness)
      (click display 100)
      (ok (null (recorder-double-clicks recorder)) "not the first")
      (mouse display :down 102 :clicks 2)
      (ok (null (recorder-double-clicks recorder)) "not while the second is held")
      (mouse display :motion 106 :button :button-1)
      (mouse display :up 106)
      (ok (equal (recorder-double-clicks recorder) '(((100 10) (102 10) (0 0))))
          "but once it is released, with where each was pressed")
      (click display 102 :clicks 3)
      (ok (= 1 (length (recorder-double-clicks recorder))) "not the third")
      (click display 100)
      (mouse display :down 100 :clicks 2 :button :button-3)
      (mouse display :up 100 :button :button-3)
      (ok (= 1 (length (recorder-double-clicks recorder))) "only of the left button"))))

(deftest a-double-click-that-drags-is-none
  (let ((chrome::*surfaces* '())
        (chrome::*captured-surface* nil)
        (chrome::*hovered-surface* nil))
    (multiple-value-bind (display recorder) (double-click-harness)
      (click display 100)
      (mouse display :down 100 :clicks 2)
      (mouse display :motion 130 :button :button-1)
      (mouse display :motion 100 :button :button-1)
      (mouse display :up 100)
      (ok (null (recorder-double-clicks recorder)) "a drag on the surface, even back")
      (click display 100)
      (mouse display :down 100 :clicks 2)
      (mouse display :up 100 :window-origin '(40 0))
      (ok (null (recorder-double-clicks recorder))
          "a drag of the window, which moves with the mouse")
      (click display 100)
      (mouse display :down 100 :clicks 2)
      (chrome:cancel-double-click)
      (mouse display :up 100)
      (ok (null (recorder-double-clicks recorder))
          "SDL telling that the window moved")
      (click display 100)
      (mouse display :down 100 :clicks 2)
      (mouse display :up 100 :button :button-3)
      (ok (null (recorder-double-clicks recorder)) "another button's release"))))

(deftest a-double-click-does-not-start-with-a-drag
  ;; Click counts as SDL gives them: they go on through the presses in a
  ;; row, whatever each did.
  (let ((chrome::*surfaces* '())
        (chrome::*captured-surface* nil)
        (chrome::*hovered-surface* nil))
    (multiple-value-bind (display recorder) (double-click-harness)
      (flet ((count-is (n description)
               (ok (= n (length (recorder-double-clicks recorder))) description)))
        (mouse display :down 100)
        (mouse display :motion 130 :button :button-1)
        (mouse display :up 130)
        (click display 130 :clicks 2)
        (count-is 0 "not after a drag on the surface")
        (click display 130 :clicks 3)
        (count-is 1 "but a double-click right after it is one")
        (ok (equal (first (recorder-double-clicks recorder)) '((130 10) (130 10) (0 0))))
        (mouse display :down 100)
        (mouse display :up 100 :window-origin '(40 0))
        (click display 100 :clicks 2 :window-origin '(40 0))
        (count-is 1 "not after a drag of the window, which moves with the mouse")
        (click display 100 :clicks 3 :window-origin '(40 0))
        (count-is 2 "but a double-click right after it is one")
        (click display 100)
        (chrome:cancel-double-click)
        (click display 100 :clicks 2)
        (count-is 2 "not after SDL told that the window moved since")
        (mouse display :down 100 :y 300)
        (mouse display :up 100 :y 300)
        (click display 100 :clicks 2)
        (count-is 2 "not after a click on the editor")
        (click display 100)
        (click display 150 :clicks 2)
        (count-is 2 "not after a click elsewhere on the surface")
        (click display 150 :clicks 3)
        (count-is 3 "but a double-click right after it is one")
        (click display 100)
        (click display 100 :clicks 2)
        (click display 100 :clicks 3)
        (count-is 4 "a triple-click is one double-click")
        (click display 100 :clicks 4)
        (count-is 4 "and so is a quadruple-click")
        (click display 100)
        (click display 100 :clicks 2)
        (count-is 5 "a new run of presses makes one again")
        ;; The zoom moves the window, and SDL tells.
        (chrome:cancel-double-click)
        (click display 100 :clicks 3 :window-origin '(40 0))
        (click display 100 :clicks 4 :window-origin '(40 0))
        (count-is 5 "even when the double-click moved the window")
        (click display 100 :window-origin '(40 0))
        (click display 100 :clicks 2 :window-origin '(40 0))
        (count-is 6 "until a new run of presses")
        ;; The zoom runs while the third press is down: SDL tells that the
        ;; window moved between its :down and its :up.
        (click display 100 :window-origin '(40 0))
        (click display 100 :clicks 2 :window-origin '(40 0))
        (count-is 7 "a quintuple-click starts with a double-click")
        (mouse display :down 100 :clicks 3 :window-origin '(40 0))
        (chrome:cancel-double-click)
        ;; The zoom moved the bar from under the pointer: the release is
        ;; elsewhere on it.
        (mouse display :up 140 :window-origin '(0 0))
        (click display 140 :clicks 4)
        (click display 140 :clicks 5)
        (count-is 7 "and the window moving under its third press makes no other")
        ;; The zoom moved the bar from under the pointer: the third press
        ;; lands on the editor.
        (click display 100)
        (click display 100 :clicks 2)
        (count-is 8 "another quintuple-click starts with a double-click")
        (mouse display :down 100 :y 300 :clicks 3)
        (mouse display :up 100 :y 300)
        (click display 100 :clicks 4)
        (click display 100 :clicks 5)
        (count-is 8 "and its third press on the editor makes no other")
        ;; A new run that starts on the editor: SDL counts its presses on
        ;; through those on the bar.
        (mouse display :down 100 :y 300)
        (mouse display :up 100 :y 300)
        (click display 100 :clicks 2)
        (click display 100 :clicks 3)
        (count-is 9 "a new run started on the editor ends a spent one")
        ;; The third press drags the window, which keeps the pointer where
        ;; it was on the window.
        (mouse display :down 100 :clicks 4)
        (chrome:cancel-double-click)
        (mouse display :up 100 :window-origin '(40 0))
        (click display 100 :clicks 5 :window-origin '(40 0))
        (click display 100 :clicks 6 :window-origin '(40 0))
        (count-is 10 "a press of a spent run that drags the window ends it")
        ;; And when the window's origin tells it, SDL telling only later.
        (mouse display :down 100 :clicks 7 :window-origin '(40 0))
        (mouse display :up 100 :window-origin '(0 0))
        (click display 100 :clicks 8)
        (click display 100 :clicks 9)
        (count-is 11 "even when SDL tells of the move only after the release")
        ;; The third press drags on the bar.
        (mouse display :down 100 :clicks 10)
        (mouse display :motion 130 :button :button-1)
        (mouse display :up 130)
        (click display 130 :clicks 11)
        (click display 130 :clicks 12)
        (count-is 12 "a press of a spent run that drags on the bar ends it")))))

(deftest a-double-click-needs-its-first-press
  (let ((chrome::*surfaces* '())
        (chrome::*captured-surface* nil)
        (chrome::*hovered-surface* nil))
    (multiple-value-bind (display recorder) (double-click-harness)
      (click display 100 :clicks 2)
      (ok (null (recorder-double-clicks recorder))
          "not when it was not seen, as when it was on the editor of another app's window")
      (click display 100)
      (chrome:forget-clicks)
      (click display 100 :clicks 2)
      (ok (null (recorder-double-clicks recorder))
          "nor when it came before the window lost focus"))))
