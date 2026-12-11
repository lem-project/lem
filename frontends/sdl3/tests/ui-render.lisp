(defpackage :lem-sdl3/tests/ui-render
  (:use :cl :rove)
  (:local-nicknames (:display :lem-sdl3/display)
                    (:ffi :lem-sdl3/ffi)
                    (:ui :lem-sdl3/ui-layout)
                    (:ui-render :lem-sdl3/ui-render)))
(in-package :lem-sdl3/tests/ui-render)

;;; Elements laid out and drawn by the real renderer onto SDL's software
;;; renderer, with no window, then checked pixel by pixel.

(defclass stub-display ()
  ((renderer :initarg :renderer :reader display:display-renderer)
   (font :initarg :font :accessor display:display-latin-font))
  (:documentation "Just what the UI renderer asks of a display."))

(defmethod display:display-foreground-color ((display stub-display))
  (lem:make-color 255 255 255))

(cffi:defcfun ("SDL_ReadSurfacePixel" %read-surface-pixel) :bool
  (surface :pointer) (x :int) (y :int)
  (r (:pointer :uint8)) (g (:pointer :uint8)) (b (:pointer :uint8)) (a (:pointer :uint8)))

(defun call-with-surface-display (function)
  "Call FUNCTION with a stub display drawing onto a black 100 by 60 surface,
and that surface."
  (sdl3-ttf:init)
  (let* ((surface (sdl3:create-surface 100 60 :rgba8888))
         (renderer (sdl3:create-software-renderer surface))
         (font (ffi:open-font (lem-sdl3/resource:get-resource-pathname
                               "resources/fonts/NotoSansMono-Regular.ttf")
                              20)))
    (unwind-protect
         (progn
           (ffi:set-render-draw-color renderer 0 0 0)
           (ffi:render-clear renderer)
           (funcall function
                    (make-instance 'stub-display :renderer renderer :font font)
                    surface))
      (ffi:close-font font)
      (sdl3:destroy-renderer renderer)
      (sdl3:destroy-surface surface)
      (sdl3-ttf:quit))))

(defmacro with-surface-display ((display surface) &body body)
  `(call-with-surface-display (lambda (,display ,surface) ,@body)))

(defun draw (display root &optional (cache (ui-render:make-text-cache)))
  (ui-render:render-commands cache display
                             (ui:layout root 0 0 100 60
                                        (ui-render:display-measure-function display)))
  (sdl3:flush-renderer (display:display-renderer display))
  cache)

(defun pixel (surface x y)
  "The pixel at X, Y of SURFACE as :BLACK, :RED, :WHITE or :OTHER."
  (cffi:with-foreign-objects ((r :uint8) (g :uint8) (b :uint8) (a :uint8))
    (%read-surface-pixel surface x y r g b a)
    (let ((rgb (list (cffi:mem-ref r :uint8) (cffi:mem-ref g :uint8) (cffi:mem-ref b :uint8))))
      (cond ((equal rgb '(0 0 0)) :black)
            ((equal rgb '(255 0 0)) :red)
            ((equal rgb '(255 255 255)) :white)
            (t :other)))))

(deftest rectangles
  (with-surface-display (display surface)
    (draw display (ui:element :width 40 :height 20 :background "#ff0000"))
    (ok (eq :red (pixel surface 0 0)))
    (ok (eq :red (pixel surface 39 19)))
    (ok (eq :black (pixel surface 40 10)) "nothing past it")))

(deftest rounded-rectangles
  (with-surface-display (display surface)
    (draw display (ui:element :width 40 :height 40 :radius 12 :background "#ff0000"))
    (ok (eq :black (pixel surface 1 1)) "the corner is cut")
    (ok (eq :red (pixel surface 20 20)) "the middle is filled")
    (ok (eq :red (pixel surface 20 1)) "and the edges between the corners")))

(deftest borders
  (with-surface-display (display surface)
    (draw display (ui:element :width 40 :height 40 :border-color "#ffffff" :border-width 2))
    (ok (eq :white (pixel surface 1 20)))
    (ok (eq :black (pixel surface 20 20)) "a square border leaves the inside")
    (draw display (ui:element :padding '(0 50) :children
                              (list (ui:element :width 40 :height 40 :radius 10
                                                :border-color "#ffffff" :border-width 2))))
    (ok (eq :white (pixel surface 70 1)))
    (ok (eq :black (pixel surface 70 20)) "and so does a rounded one")
    (ok (eq :black (pixel surface 51 1)) "outside its corner")))

(deftest clipping
  (with-surface-display (display surface)
    (draw display (ui:element :width 20 :height 20 :clip t
                              :children (list (ui:element :width 60 :height 20
                                                          :background "#ff0000"))))
    (ok (eq :red (pixel surface 10 10)))
    (ok (eq :black (pixel surface 30 10)) "the child is cut off at its parent's edge")
    (draw display (ui:element :width 60 :height 10 :background "#ffffff"))
    (ok (eq :white (pixel surface 30 5)) "and the clip ends with its parent")))

(deftest text-and-its-cache
  (with-surface-display (display surface)
    (let ((cache (draw display (ui:text-element "WW" :font :mono))))
      (ok (loop :for x :below 30 :thereis (loop :for y :below 30
                                                 :thereis (eq :white (pixel surface x y))))
          "the text is drawn")
      (ok (= 1 (hash-table-count (ui-render::text-cache-entries cache))) "and kept")
      (draw display (ui:element) cache)
      (ok (zerop (hash-table-count (ui-render::text-cache-entries cache)))
          "until a frame does not draw it"))))

(deftest text-follows-its-font-when-the-font-changes
  ;; Moving the window to a monitor of another density reopens the fonts at
  ;; another size; text drawn before must not keep the old size.
  (with-surface-display (display surface)
    (declare (ignore surface))
    (let* ((cache (ui-render:make-text-cache))
           (small (nth-value 2 (ui-render::text-texture cache display "WW" :mono "#ffffff")))
           (old-font (display:display-latin-font display))
           (big-font (ffi:open-font (lem-sdl3/resource:get-resource-pathname
                                     "resources/fonts/NotoSansMono-Regular.ttf")
                                    40)))
      (unwind-protect
           (progn
             (setf (display:display-latin-font display) big-font)
             (ok (< small (nth-value 2 (ui-render::text-texture cache display "WW" :mono
                                                                "#ffffff")))
                 "the same text in the bigger font is drawn bigger"))
        (setf (display:display-latin-font display) old-font)
        (ui-render:release-text-cache cache)
        (ffi:close-font big-font)))))

(deftest translucent-colours-blend-with-what-is-under-them
  (with-surface-display (display surface)
    (draw display (ui:element :width 40 :height 20 :background "#ff0000"
                              :children (list (ui:element :width 20 :height 20
                                                          :background (ui-render:translucent
                                                                       "#ffffff" 0.5)))))
    (ok (eq :other (pixel surface 10 10)) "neither red nor white: pink")
    (ok (eq :red (pixel surface 30 10)) "and the rest untouched")))
