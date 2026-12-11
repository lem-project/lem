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
           :compute-insets
           :update-insets
           :render-chrome
           :render-surface
           :surface-mouse-event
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

(defvar *captured-surface* nil
  "The surface a mouse button was pressed on, which gets the mouse's events
until the button is released, or NIL.")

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
corner is on SURFACE, rather than passing through to what is under it.
Called on the main thread, so it may only read what SURFACE kept of the
last frame."))

(defclass surface ()
  ((side :initarg :side
         :reader surface-side
         :type (member :top :bottom :left :right :overlay)
         :documentation "The edge of the window the surface lies along, or
:overlay for one over the whole window, the editor's cells included, that
takes no room from them: a modal dialog's.")
   (size :initarg :size
         :initform 0
         :reader surface-size
         :documentation "The surface's thickness across its edge, in window
coordinates (points on macOS): the display's scale turns it into pixels.")
   (render-function :initarg :render-function
                    :initform nil
                    :reader surface-render-function
                    :documentation "Called with the display, the surface's
width and its height in pixels to draw it, by the default render-surface.")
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
   (mouse-function :initarg :mouse-function
                   :initform nil
                   :reader surface-mouse-function
                   :documentation "Called with surface-mouse-event's KIND,
X, Y and BUTTON by its default method, or NIL to ignore the mouse."))
  (:documentation "A band of UI chrome along one edge of the window."))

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

(defun surface-rects (surfaces display)
  "Return where SURFACES lie on DISPLAY, as a list of (SURFACE X Y WIDTH
HEIGHT) in pixels, bottom to top: the edge bands, then the overlays.  The
top and bottom bands span the whole width; the left and right bands fill the
height between them; an overlay covers everything."
  (let* ((width (display:display-width display))
         (height (display:display-height display))
         (offsets (list :top 0 :bottom 0 :left 0 :right 0))
         (insets (compute-insets surfaces display))
         (middle-top (first insets))
         (middle-height (max 0 (- height (first insets) (third insets)))))
    (loop :for surface :in (stable-sort (copy-list surfaces) #'<
                                        :key (lambda (surface)
                                               (if (eq :overlay (surface-side surface)) 1 0)))
          :for side := (surface-side surface)
          :for size := (surface-pixel-size surface display)
          :for offset := (getf offsets side 0)
          :collect (list* surface
                          (ecase side
                            (:overlay (list 0 0 width height))
                            (:top (list 0 offset width size))
                            (:bottom (list 0 (- height offset size) width size))
                            (:left (list offset middle-top size middle-height))
                            (:right (list (- width offset size) middle-top size middle-height))))
          :unless (eq side :overlay)
            :do (incf (getf offsets side) size))))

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
mouse passes through there (see surface-hit-p) are not found."
  (loop :for (surface x y width height) :in (reverse (surface-rects *surfaces* display))
        :when (and (<= x pixel-x) (< pixel-x (+ x width))
                   (<= y pixel-y) (< pixel-y (+ y height))
                   (surface-hit-p surface (- pixel-x x) (- pixel-y y)))
          :return (values surface (- pixel-x x) (- pixel-y y))))

(defun surface-origin (surface display)
  "Return SURFACE's top-left corner on DISPLAY, as values X and Y."
  (let ((rect (rest (assoc surface (surface-rects *surfaces* display)))))
    (values (first rect) (second rect))))

(defun chrome-mouse-event (display kind pixel-x pixel-y button)
  "Give the mouse event KIND at PIXEL-X, PIXEL-Y (DISPLAY's pixels) to the
chrome it belongs to, and return true if chrome took it.  A press on a
surface is that surface's until the button is released, as is everything the
mouse does meanwhile; a press on the editor stays the editor's, even while it
drags over chrome."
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
    (case kind
      (:down (setf *captured-surface* surface))
      (:up (setf *captured-surface* nil)))
    (when surface
      (lem:send-event (lambda () (surface-mouse-event surface kind x y button)))
      t)))

(defun scale-insets (display)
  "Size DISPLAY's insets for its new scale, before the editor lays its
windows out for it."
  (setf (display:display-insets display) (compute-insets *surfaces* display)))

(display:add-post-display-change-hook 'scale-insets)
