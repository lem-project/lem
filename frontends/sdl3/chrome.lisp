(defpackage :lem-sdl3/chrome
  (:use :cl)
  (:local-nicknames (:display :lem-sdl3/display)
                    (:ffi :lem-sdl3/ffi))
  (:export :surface
           :surface-side
           :surface-size
           :register-surface
           :unregister-surface
           :surface-rects
           :surface-origin
           :surface-order
           :surface-registered-p
           :surface-hit-p
           :surface-inner-p
           :resize-surface
           :compute-insets
           :update-insets
           :render-chrome
           :render-surface
           :surface-mouse-event
           :surface-double-click
           :surface-drag-window
           :surface-passes-drag-p
           :cancel-double-click
           :forget-clicks
           :release-surface
           :chrome-mouse-event)
  (:documentation "UI chrome for the SDL3 frontend: surfaces drawn in pixels
along the edges of the window, outside the editor's cells.  Each surface takes
a band of one edge; the editor's cells fill what the surfaces leave (see
lem-sdl3/display:display-insets)."))
(in-package :lem-sdl3/chrome)

(defvar *surfaces* '()
  "The registered chrome surfaces, in the order they were registered: on each
edge the first is outermost.  A registry, like Lem's hook variables; change it
with register-surface and unregister-surface.")

(defconstant +double-click-slop+ 8
  "How far, in pixels, the pointer may move between the second press of a
double-click and its release before it is a drag instead.")

(defvar *captured-surface* nil
  "The surface a mouse button was pressed on, which gets the mouse's events
until the button is released; :WINDOW while the press drags the window (see
surface-drag-window), which chrome takes the mouse's events for until then;
or NIL.")

(defvar *hovered-surface* nil
  "The surface the pointer was last over, or NIL, told with a :leave event
when the pointer leaves it.")

(defgeneric render-surface (surface display width height)
  (:documentation "Draw SURFACE on DISPLAY, WIDTH by HEIGHT pixels.  Called
on the main thread with the renderer held and its viewport set to the
surface's rectangle, so it draws from 0, 0."))

(defgeneric surface-mouse-event (surface kind x y button)
  (:documentation "Handle the mouse event KIND (:down, :up, :motion or
:wheel) at X, Y pixels from SURFACE's top-left corner, with BUTTON (or the
wheel's notches for :wheel), or :leave (with X, Y and BUTTON NIL) when the
pointer has left SURFACE.  Called on the editor thread."))

(defgeneric release-surface (surface display)
  (:documentation "Free what SURFACE holds of DISPLAY's renderer, such as
textures, once it is unregistered.  Called on the main thread with the
renderer held.")
  (:method (surface display)
    (declare (ignore surface display))))

(defgeneric surface-hit-p (surface x y)
  (:documentation "True if the mouse at X, Y pixels from SURFACE's top-left
corner is on SURFACE, rather than passing through to what is under it, or
:EDITOR if it is on the editor's own drawing over the surfaces under it (a
popup over a scrollbar), which the editor gets, not they.  Called on the
main thread, so it may only read what SURFACE kept of the last frame."))

(defclass surface ()
  ((side :initarg :side
         :reader surface-side
         :type (member :top :bottom :left :right :overlay)
         :documentation "The edge of the window the surface lies along, or
:overlay for one over the whole window, the editor's cells included, that
takes no room from them: a modal dialog's.")
   (size :initarg :size
         :initform 0
         :accessor surface-size
         :documentation "The surface's thickness across its edge, in window
coordinates (points on macOS): the display's scale turns it into pixels.")
   (render-function :initarg :render-function
                    :initform nil
                    :reader surface-render-function
                    :documentation "Called with the display, the surface's
width and its height in pixels to draw it, by the default render-surface.")
   (inner :initarg :inner
          :initform nil
          :reader surface-inner-p
          :documentation "True for a top or bottom band that lies between
the left and right bands, over or under the editor alone, as Zed's tab bar
does between its docks; false for one across the whole window.")
   (order :initarg :order
          :initform 0
          :reader surface-order
          :documentation "Where the surface goes among the others on its
edge: lower is outermost.  Surfaces of the same order go in the order they
were registered.")
   (hit-test-p :initarg :hit-test-p
               :initform t
               :reader surface-hit-test-p
               :documentation "NIL for a surface the mouse passes through to
what is under it, such as a tooltip.")
   (press :initform nil
          :accessor surface-press
          :documentation "The left press on the surface that is down and has
not dragged, as (X Y WINDOW-ORIGIN STATE FIRST): where it was, where the
window was, and STATE :SECOND if it is the second press of a double-click,
whose first press was at FIRST, (X Y); :SPENT if it comes in the same run of
presses after a double-click; else NIL.")
   (last-click :initform nil
               :accessor surface-last-click
               :documentation "What the last press tells of the next: as
(X Y WINDOW-ORIGIN), a left click on the surface that neither dragged nor
moved the window, which a double-click may start with; :SPOILED, a press
that no double-click may start with, such as a drag or a press elsewhere;
:SPENT, a press that ended a double-click or came after one in the same run
of presses, which no press of that run may start another with; or NIL,
none seen.")
   (mouse-function :initarg :mouse-function
                   :initform nil
                   :reader surface-mouse-function
                   :documentation "Called with surface-mouse-event's KIND,
X, Y and BUTTON by its default method, or NIL to ignore the mouse."))
  (:documentation "A band of UI chrome along one edge of the window."))

(defgeneric surface-double-click (surface first second window-origin)
  (:documentation "Handle a double-click of the left button on SURFACE whose
presses were at FIRST and SECOND, each (X Y) pixels from SURFACE's top-left
corner, the window being at
WINDOW-ORIGIN (see chrome-mouse-event), told after the :up
surface-mouse-event of the second's release.  Neither press dragged or
moved the window.  The press is over by then, so the method may
minimize the window or start a modal loop; one that acts later should
first check that the window is still at WINDOW-ORIGIN.  Called on the
editor thread.  By default, nothing.")
  (:method (surface first second window-origin)
    (declare (ignore surface first second window-origin))))

(defgeneric surface-drag-window (surface x y)
  (:documentation "Start dragging the window with the mouse, if a left press
on SURFACE at X, Y pixels from its top-left corner should, now that it has
moved past +double-click-slop+, and return true if it did: the drag then
takes the rest of the press, which is no longer SURFACE's.  Called on the
main thread, while the motion that went past the slop is handled, so it may
only read what SURFACE kept of the last frame.  By default, NIL.")
  (:method (surface x y)
    (declare (ignore surface x y))
    nil))

(defgeneric surface-passes-drag-p (surface x y)
  (:documentation "True if a left press on SURFACE, an overlay, at X, Y
pixels from its top-left corner, that does not drag the window itself, may
drag it from the surface under it (see surface-drag-window), as where a
modal dialog has nothing of its own over the title bar.  Called on the main
thread.  By default, NIL: the overlay keeps the press.")
  (:method (surface x y)
    (declare (ignore surface x y))
    nil))

(defmethod surface-hit-p ((surface surface) x y)
  (declare (ignore x y))
  (surface-hit-test-p surface))

(defmethod render-surface ((surface surface) display width height)
  (alexandria:when-let ((function (surface-render-function surface)))
    (funcall function display width height)))

(defmethod surface-mouse-event ((surface surface) kind x y button)
  (alexandria:when-let ((function (surface-mouse-function surface)))
    (funcall function kind x y button)))

(defun surface-pixel-size (surface display)
  "SURFACE's thickness in DISPLAY's pixels."
  (destructuring-bind (scale-x scale-y) (display:display-scale display)
    (* (surface-size surface)
       (round (if (member (surface-side surface) '(:top :bottom)) scale-y scale-x)))))

(defun compute-insets (surfaces display)
  "Return what SURFACES take from each edge of DISPLAY, in pixels, as
(TOP RIGHT BOTTOM LEFT)."
  (flet ((side-total (side)
           (loop :for surface :in surfaces
                 :when (eq side (surface-side surface))
                   :sum (surface-pixel-size surface display))))
    (list (side-total :top) (side-total :right) (side-total :bottom) (side-total :left))))

(defun band-thickness (surfaces display side &optional (inner nil inner-given))
  "What SURFACES on SIDE take from it, in pixels: the inner ones or the
outer ones only when INNER is given."
  (loop :for surface :in surfaces
        :when (and (eq side (surface-side surface))
                   (or (not inner-given) (eq (not inner) (not (surface-inner-p surface)))))
          :sum (surface-pixel-size surface display)))

(defun surface-rects (surfaces display)
  "Return where SURFACES lie on DISPLAY, as a list of (SURFACE X Y WIDTH
HEIGHT) in pixels, bottom to top: the edge bands, then the overlays.  The
outer top and bottom bands span the whole width; the left and right bands
fill the height between them; the inner top and bottom bands (see
surface-inner-p) lie inside those, between the left and right bands, over
and under the editor; an overlay covers everything."
  (let* ((width (display:display-width display))
         (height (display:display-height display))
         (outer-top (band-thickness surfaces display :top nil))
         (outer-bottom (band-thickness surfaces display :bottom nil))
         (left (band-thickness surfaces display :left))
         (right (band-thickness surfaces display :right))
         (middle-height (max 0 (- height outer-top outer-bottom)))
         (inner-width (max 0 (- width left right)))
         (offsets (list :top 0 :bottom 0 :left 0 :right 0
                        :inner-top outer-top :inner-bottom outer-bottom)))
    (loop :for surface :in (stable-sort (copy-list surfaces) #'<
                                        :key (lambda (surface)
                                               (if (eq :overlay (surface-side surface)) 1 0)))
          :for side := (surface-side surface)
          :for key := (if (and (surface-inner-p surface) (member side '(:top :bottom)))
                          (if (eq side :top) :inner-top :inner-bottom)
                          side)
          :for size := (surface-pixel-size surface display)
          :for offset := (getf offsets key 0)
          :collect (list* surface
                          (ecase key
                            (:overlay (list 0 0 width height))
                            (:top (list 0 offset width size))
                            (:bottom (list 0 (- height offset size) width size))
                            (:inner-top (list left offset inner-width size))
                            (:inner-bottom (list left (- height offset size) inner-width size))
                            (:left (list offset outer-top size middle-height))
                            (:right (list (- width offset size) outer-top size middle-height))))
          :unless (eq side :overlay)
            :do (incf (getf offsets key) size))))

(defun update-insets (display)
  "Set DISPLAY's insets to what the registered surfaces take, and if that
changed them, have the editor lay its windows out again at the new size."
  (let ((insets (compute-insets *surfaces* display)))
    (unless (equal insets (display:display-insets display))
      (setf (display:display-insets display) insets)
      (lem:send-event (lambda () (lem:update-on-display-resized))))))

(defun register-surface (surface)
  "Add SURFACE to the window's chrome, in its order (see surface-order)
among the surfaces already on its edge, and make room for it."
  (setf *surfaces* (stable-sort (append (remove surface *surfaces*) (list surface))
                                #'< :key #'surface-order))
  (alexandria:when-let ((display (display:current-display)))
    (update-insets display))
  surface)

(defun resize-surface (surface size)
  "Make SURFACE SIZE points thick, and the editor fit what is left."
  (unless (eql size (surface-size surface))
    (setf (surface-size surface) size)
    (alexandria:when-let ((display (display:current-display)))
      (update-insets display))))

(defun surface-registered-p (surface)
  "True if SURFACE is part of the window's chrome."
  (not (null (member surface *surfaces*))))

(defun unregister-surface (surface)
  "Remove SURFACE from the window's chrome and give its room back to the
editor."
  (setf *surfaces* (remove surface *surfaces*))
  (when (eq surface *captured-surface*)
    (setf *captured-surface* nil))
  (when (eq surface *hovered-surface*)
    (setf *hovered-surface* nil))
  (alexandria:when-let ((display (display:current-display)))
    (display:with-renderer (display)
      (release-surface surface display))
    (update-insets display)))

(defun render-chrome (display)
  "Draw every surface onto DISPLAY's texture.  Called on the main thread
with the renderer held, after the views are composited, so chrome is drawn
over anything that reaches into it."
  (let ((renderer (display:display-renderer display)))
    (ffi:set-render-target renderer (display:display-texture display))
    (loop :for (surface x y width height) :in (surface-rects *surfaces* display)
          :when (and (plusp width) (plusp height))
            :do (ffi:set-render-viewport renderer x y width height)
                (unwind-protect
                     (render-surface surface display width height)
                  (ffi:set-render-viewport renderer)))))

(defun surface-at (display pixel-x pixel-y)
  "Return the topmost surface under PIXEL-X, PIXEL-Y on DISPLAY and the
point's position from the surface's top-left corner, or NIL.  While an
overlay is up, that is the overlay wherever the point is.  Surfaces the
mouse passes through there (see surface-hit-p) are not found, nor any under
a surface that gives the point to the editor."
  (loop :for (surface x y width height) :in (reverse (surface-rects *surfaces* display))
        :for hit := (and (<= x pixel-x) (< pixel-x (+ x width))
                         (<= y pixel-y) (< pixel-y (+ y height))
                         (surface-hit-p surface (- pixel-x x) (- pixel-y y)))
        :when (eq hit :editor)
          :return nil
        :when hit
          :return (values surface (- pixel-x x) (- pixel-y y))))

(defun surface-origin (surface display)
  "Return SURFACE's top-left corner on DISPLAY, as values X and Y."
  (let ((rect (rest (assoc surface (surface-rects *surfaces* display)))))
    (values (first rect) (second rect))))

(defun chrome-mouse-event (display kind pixel-x pixel-y button
                           &key (clicks 1) window-origin (left-button-down-p (constantly t)))
  "Give the mouse event KIND at PIXEL-X, PIXEL-Y (DISPLAY's pixels) to the
chrome it belongs to, and return true if chrome took it.  CLICKS counts the
presses in a row for :down.  LEFT-BUTTON-DOWN-P is a function of no
arguments that tells whether the left button is down now, as the platform
has it: called during a drag of the window, its NIL ends a drag whose
release was not told.  The release of the second press of the left
button is also told to the surface with surface-double-click, if both
presses were on the surface, close together, and neither dragged or moved
the window: WINDOW-ORIGIN, where the window is on the screen at a :down or
:up, in any unit, was the same throughout, and cancel-double-click was not
called, as it is when the window moves.  After a double-click, no press of
the same run of presses (CLICKS 2 or more) makes another, whatever it did:
the zoom of the double-click may move the window under the next press, and
SDL's run ends at a press counted 1 anyway, which a drag of the window,
being longer than the double-click time, nearly always comes before.  A
press on a surface is that surface's until the button is released, as is
everything the mouse does meanwhile, unless the surface drags the window
for it (see surface-drag-window): then chrome takes the rest of the press,
and no one hears of it.  A press on the editor stays the editor's, even
while it drags over chrome."
  (when (eq *captured-surface* :window)
    ;; The left release, or a motion with no button held, ends the drag; a
    ;; new left press, or any event with the left button up after all, if
    ;; the release was not told, goes on as any.  The wheel and other
    ;; buttons meanwhile are the drag's.
    (cond ((and (eq kind :up) (eq button :button-1))
           (setf *captured-surface* nil)
           (return-from chrome-mouse-event t))
          ((or (and (eq kind :motion) (null button))
               (and (eq kind :down) (eq button :button-1))
               (not (funcall left-button-down-p)))
           (setf *captured-surface* nil))
          (t
           (return-from chrome-mouse-event t))))
  (multiple-value-bind (surface x y)
      (if *captured-surface*
          (multiple-value-bind (origin-x origin-y) (surface-origin *captured-surface* display)
            (if origin-x
                (values *captured-surface* (- pixel-x origin-x) (- pixel-y origin-y))
                nil))
          (surface-at display pixel-x pixel-y))
    (when (and (null *captured-surface*)
               (not (and surface (eq :overlay (surface-side surface))))
               (or (eq kind :up) (and (eq kind :motion) button)))
      ;; The end of a press, or a drag, that began on the editor.  An
      ;; overlay is modal: it takes even those.
      (setf surface nil))
    (when (and *hovered-surface* (not (eq surface *hovered-surface*)))
      (let ((left *hovered-surface*))
        (lem:send-event (lambda () (surface-mouse-event left :leave nil nil nil)))))
    (setf *hovered-surface* surface)
    (when (eq kind :down)
      ;; A press elsewhere comes between the clicks of this surface.  A
      ;; spent run stays spent while the presses go on (CLICKS 2 or more):
      ;; the zoom of a double-click can move the bar from under the pointer,
      ;; and the run's next press lands elsewhere.  A press that starts a
      ;; new run ends it.
      (dolist (other *surfaces*)
        (unless (eq other surface)
          (setf (surface-press other) nil)
          (unless (and (eq (surface-last-click other) :spent)
                       (integerp clicks)
                       (<= 2 clicks))
            (setf (surface-last-click other) :spoiled)))))
    (when (and surface (window-drag-p display surface kind x y button))
      ;; The window is dragged: the press is no click (its :down already
      ;; left no click to start a double-click with), and the surface hears
      ;; no more of it.
      (setf (surface-press surface) nil
            *captured-surface* :window
            *hovered-surface* nil)
      (lem:send-event (lambda () (surface-mouse-event surface :leave nil nil nil)))
      (return-from chrome-mouse-event t))
    (let ((double-click
            (and surface (note-double-click surface kind x y button clicks window-origin))))
      (case kind
        (:down (setf *captured-surface* surface))
        (:up (setf *captured-surface* nil)))
      (when surface
        (lem:send-event (lambda ()
                          (surface-mouse-event surface kind x y button)
                          (when double-click
                            (apply #'surface-double-click surface double-click))))
        t))))

(defun window-drag-p (display surface kind x y button)
  "Return true if the mouse event KIND at X, Y on SURFACE, with BUTTON, is
the motion that takes SURFACE's left press past +double-click-slop+ and the
surface started dragging the window for it (see surface-drag-window).  An
overlay that does not, and lets the press pass (see surface-passes-drag-p),
hands it to the surface under it on DISPLAY, as a modal dialog does where
it has nothing of its own over the title bar: the window still drags from
it."
  (let ((press (surface-press surface)))
    (and (eq kind :motion)
         button
         press
         (eq surface *captured-surface*)
         (not (near-point-p press x y))
         (or (surface-drag-window surface (first press) (second press))
             (and (eq :overlay (surface-side surface))
                  (surface-passes-drag-p surface (first press) (second press))
                  (multiple-value-bind (origin-x origin-y) (surface-origin surface display)
                    (multiple-value-bind (under under-x under-y)
                        (surface-under-overlays display
                                                (+ origin-x (first press))
                                                (+ origin-y (second press)))
                      (and under (surface-drag-window under under-x under-y)))))))))

(defun surface-under-overlays (display pixel-x pixel-y)
  "Return the topmost surface other than an overlay under PIXEL-X, PIXEL-Y
on DISPLAY and the point's position from its top-left corner, or NIL."
  (loop :for (surface x y width height) :in (reverse (surface-rects *surfaces* display))
        :when (and (not (eq :overlay (surface-side surface)))
                   (<= x pixel-x) (< pixel-x (+ x width))
                   (<= y pixel-y) (< pixel-y (+ y height)))
          :return (values surface (- pixel-x x) (- pixel-y y))))

(defun near-point-p (point x y)
  "Return true if X, Y is within +double-click-slop+ of POINT, a list that
starts with X and Y."
  (<= (max (abs (- x (first point))) (abs (- y (second point))))
      +double-click-slop+))

(defun note-double-click (surface kind x y button clicks window-origin)
  "Keep SURFACE's press and last click (see surface-press) up to date with
the mouse event KIND at X, Y with BUTTON and CLICKS, the window being at
WINDOW-ORIGIN.  Return, for the release that ends a double-click, the
arguments of surface-double-click after SURFACE, else NIL."
  (case kind
    (:down
     ;; CLICKS counts the presses in a row whatever they did, so a press
     ;; after a drag can have any count: what the last press did decides.
     ;; A press with no press seen before it, as at startup, starts none.
     (let* ((last (surface-last-click surface))
            (run-p (and (integerp clicks) (<= 2 clicks)))
            (state (cond ((not run-p) nil)
                         ((eq last :spent) :spent)
                         ((and (consp last)
                               (near-point-p last x y)
                               (equal (third last) window-origin))
                          :second))))
       ;; A spent run stays spent while the press is down, as the window
       ;; may move under it (cancel-double-click) before its release.
       (setf (surface-last-click surface) (cond ((not (eq button :button-1)) :spoiled)
                                                ((eq state :spent) :spent)
                                                (t nil))
             (surface-press surface)
             (and (eq button :button-1)
                  (list x y window-origin state
                        (and (eq state :second) (list (first last) (second last)))))))
     nil)
    (:motion
     (alexandria:when-let ((press (surface-press surface)))
       (when (and button (not (near-point-p press x y)))
         (setf (surface-press surface) nil)))
     nil)
    (:up
     (when (eq button :button-1)
       (let ((press (surface-press surface)))
         (setf (surface-press surface) nil)
         ;; A press of a spent run that dragged, or that cancel-double-click
         ;; forgot, keeps the run spent.
         (unless (eq (surface-last-click surface) :spent)
           (setf (surface-last-click surface) :spoiled))
         (when (and press (equal (third press) window-origin))
           (destructuring-bind (press-x press-y origin state first) press
             (case state
               (:second
                ;; No later press of this run starts another.
                (setf (surface-last-click surface) :spent)
                (list first (list press-x press-y) origin))
               (:spent
                (setf (surface-last-click surface) :spent)
                nil)
               (t
                (setf (surface-last-click surface) (list press-x press-y origin))
                nil)))))))))

(defun cancel-double-click ()
  "Make neither the left press that is down, if any, nor the clicks before
it a double-click or the click that may start one, as when SDL tells that
the window moved: a press dragged the window.  The window's origin at a
release does not always tell, as it may be read after the move ended (see
chrome-mouse-event), and SDL may tell only after the release."
  (dolist (surface *surfaces*)
    (setf (surface-press surface) nil)
    ;; A zoom moves the window too: its run of presses stays spent.
    (unless (eq (surface-last-click surface) :spent)
      (setf (surface-last-click surface) :spoiled))))

(defun forget-clicks ()
  "Forget what the presses so far tell of a double-click, as when the window
loses focus: if macOS keeps back the press that activates it again, the
press after it must not make a double-click with one from before.  A drag
of the window is over too."
  (when (eq *captured-surface* :window)
    (setf *captured-surface* nil))
  (dolist (surface *surfaces*)
    (setf (surface-press surface) nil
          (surface-last-click surface) nil)))

(defun scale-insets (display)
  "Size DISPLAY's insets for its new scale, before the editor lays its
windows out for it."
  (setf (display:display-insets display) (compute-insets *surfaces* display)))

(display:add-post-display-change-hook 'scale-insets)
