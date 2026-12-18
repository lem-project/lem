(defpackage :lem-sdl3/ui-surface
  (:use :cl)
  (:local-nicknames (:chrome :lem-sdl3/chrome)
                    (:display :lem-sdl3/display)
                    (:ui :lem-sdl3/ui-layout)
                    (:ui-render :lem-sdl3/ui-render))
  (:export :ui-surface
           :hovered-p
           :pressed-p
           :lay-out-surface
           :element-under
           :ui-surface-root
           :ui-surface-hovered
           :ui-surface-pressed)
  (:documentation "Chrome surfaces built from ui-layout elements that
answer the mouse: the element with an id under the pointer is hovered, a
press on one is pressed, and a click (pressed and released on the same
element) calls its on-click function."))
(in-package :lem-sdl3/ui-surface)

(defclass ui-surface (chrome:surface)
  ((build :initarg :build
          :reader ui-surface-build
          :documentation "Called every frame with the surface, its width and
height in pixels and the display's scale (1, or 2 on a Retina display) to
return the element tree to draw.  It styles elements by hovered-p and
pressed-p.")
   (root :initform nil
         :accessor ui-surface-root
         :documentation "The element tree last laid out, which the mouse is
tested against.")
   (hovered :initform nil
            :accessor ui-surface-hovered
            :documentation "The id of the element under the pointer, or NIL.")
   (pressed :initform nil
            :accessor ui-surface-pressed
            :documentation "The id of the element the left button was
pressed on and not yet released, or NIL.")
   (text-cache :initform (ui-render:make-text-cache)
               :reader ui-surface-text-cache))
  (:documentation "A chrome surface drawn from ui-layout elements, with
hover, press and click."))

(defun hovered-p (surface id)
  "True if the pointer is over SURFACE's element ID."
  (equal id (ui-surface-hovered surface)))

(defun pressed-p (surface id)
  "True if SURFACE's element ID is pressed and the pointer is still over it,
so a release would click it."
  (and (equal id (ui-surface-pressed surface))
       (hovered-p surface id)))

(defun lay-out-surface (surface width height scale measure)
  "Build SURFACE's elements for WIDTH by HEIGHT pixels at SCALE, lay them
out with MEASURE, keep the tree for the mouse, and return its render
commands."
  (let ((root (funcall (ui-surface-build surface) surface width height scale)))
    (prog1 (ui:layout root 0 0 width height measure)
      (setf (ui-surface-root surface) root))))

(defmethod chrome:render-surface ((surface ui-surface) display width height)
  (ui-render:render-commands (ui-surface-text-cache surface)
                             display
                             (lay-out-surface surface width height
                                              (round (first (display:display-scale display)))
                                              (ui-render:display-measure-function display))))

(defmethod chrome:release-surface ((surface ui-surface) display)
  (declare (ignore display))
  (ui-render:release-text-cache (ui-surface-text-cache surface)))

(defun element-under (surface x y)
  "Return the element with an id under X, Y pixels in SURFACE, as last laid
out, or NIL."
  (alexandria:when-let ((root (ui-surface-root surface)))
    (ui:element-at root x y)))

(defmethod chrome:surface-mouse-event ((surface ui-surface) kind x y button)
  (let* ((element (and (not (eq kind :leave)) (element-under surface x y)))
         (id (and element (ui:element-id element)))
         (before (list (ui-surface-hovered surface) (ui-surface-pressed surface))))
    (unless (eq kind :wheel)
      (setf (ui-surface-hovered surface) id))
    (case kind
      (:down
       (when (eq button :button-1)
         (setf (ui-surface-pressed surface) id)))
      (:up
       (let ((pressed (ui-surface-pressed surface)))
         (setf (ui-surface-pressed surface) nil)
         (when (and pressed (equal pressed id))
           (alexandria:when-let ((on-click (ui:element-on-click element)))
             (funcall on-click))))))
    (unless (equal before (list (ui-surface-hovered surface) (ui-surface-pressed surface)))
      (lem:send-event #'lem:redraw-display))))
