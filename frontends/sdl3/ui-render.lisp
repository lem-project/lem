(defpackage :lem-sdl3/ui-render
  (:use :cl)
  (:local-nicknames (:display :lem-sdl3/display)
                    (:ffi :lem-sdl3/ffi)
                    (:ui :lem-sdl3/ui-layout))
  (:export :translucent
           :fill-box
           :stroke-box
           :make-text-cache
           :release-text-cache
           :display-measure-function
           :render-commands
           :make-ui-render-function)
  (:documentation "Draw lem-sdl3/ui-layout's render commands with the SDL
renderer: rectangles and borders, rounded or square, text in the display's
fonts, and clipping."))
(in-package :lem-sdl3/ui-render)

(defparameter *corner-segments* 6
  "Straight segments a rounded corner is drawn with.")

(defvar *icon-fonts* (make-hash-table)
  "The icon font (Font Awesome, bundled with Lem) opened at each size, by
size: a cache, kept for the life of the process like icon-font's.")

(defstruct (text-cache (:constructor make-text-cache ()))
  "The textures of the text drawn lately, so text that does not change is
not rendered again every frame.  Text not drawn in a frame is dropped after
it (see sweep-text-cache)."
  (entries (make-hash-table :test 'equal))
  (frame 0))

(defun translucent (color alpha)
  "COLOR drawn ALPHA (0 to 1) opaque over what is under it, as a colour the
renderer takes for a background or a border."
  (list :translucent color alpha))

(defun ensure-color (color)
  "COLOR as a lem color, from a lem color, a name or #RRGGBB string, or a
translucent colour."
  (cond ((stringp color) (lem:parse-color color))
        ((and (consp color) (eq (first color) :translucent)) (ensure-color (second color)))
        (t color)))

(defun color-alpha (color)
  "How opaque COLOR is, from 0 to 1."
  (if (and (consp color) (eq (first color) :translucent)) (third color) 1))

(defun icon-font-of-size (size)
  "Font Awesome opened at SIZE."
  (or (gethash size *icon-fonts*)
      (setf (gethash size *icon-fonts*)
            (ffi:open-font (lem-sdl3/resource:get-resource-pathname
                            "resources/fonts/fontawesome.ttf")
                           size))))

(defun display-font-of (display font)
  "The font pointer DISPLAY draws the UI font named FONT in: :UI is
proportional, :MONO the editor's own, :ICON Font Awesome, whose icons are
its private-use characters (U+F000 on), and (:LEM-ICON CODE) the font Lem
registered its icon CODE with (as file icons are), all at the editor's
size."
  (flet ((size () (lem-sdl3/font:font-config-size (display:display-font-config display))))
    (if (consp font)
        (ecase (first font)
          (:lem-icon (or (lem-sdl3/icon-font:icon-font (code-char (second font)) (size))
                         (icon-font-of-size (size)))))
        (ecase font
          (:ui (display:display-variable-pitch-font display))
          (:mono (display:display-latin-font display))
          (:icon (icon-font-of-size (size)))))))

(defun display-measure-function (display)
  "A measure function for ui-layout:layout that measures text in DISPLAY's
fonts."
  (lambda (string font)
    (ffi:string-size (display-font-of display font) string)))

(defun set-color (display color)
  (let ((color (ensure-color color)))
    (ffi:set-render-draw-color (display:display-renderer display)
                               (lem:color-red color)
                               (lem:color-green color)
                               (lem:color-blue color))))

(defun rounded-outline (x y width height radius)
  "The points around the rectangle X, Y, WIDTH, HEIGHT with corners rounded
by RADIUS, clockwise from the top-left corner's arc, the same number for any
radius, as a list of (X . Y)."
  (let ((radius (max 0 (min radius (/ width 2) (/ height 2)))))
    (loop :for (center-x center-y start) :in (list (list (+ x radius) (+ y radius) pi)
                                                   (list (- (+ x width) radius) (+ y radius) (* 1.5 pi))
                                                   (list (- (+ x width) radius) (- (+ y height) radius) 0)
                                                   (list (+ x radius) (- (+ y height) radius) (* 0.5 pi)))
          :nconc (loop :for i :to *corner-segments*
                       :for angle := (+ start (* (/ pi 2) (/ i *corner-segments*)))
                       :collect (cons (+ center-x (* radius (cos angle)))
                                      (+ center-y (* radius (sin angle))))))))

(defun render-triangles (display color points indices)
  "Draw the triangles INDICES (three to a triangle) make of POINTS, a list
of (X . Y), in COLOR."
  (let ((alpha (color-alpha color))
        (color (ensure-color color))
        (count (length points)))
    (cffi:with-foreign-objects ((vertices :float (* 8 count))
                                (index-array :int (length indices)))
      (loop :for (px . py) :in points
            :for base :from 0 :by 8
            :do (loop :for value :in (list px py
                                           (/ (lem:color-red color) 255)
                                           (/ (lem:color-green color) 255)
                                           (/ (lem:color-blue color) 255)
                                           alpha 0 0)
                      :for offset :from 0
                      :do (setf (cffi:mem-aref vertices :float (+ base offset))
                                (coerce value 'single-float))))
      (loop :for index :in indices
            :for i :from 0
            :do (setf (cffi:mem-aref index-array :int i) index))
      (let ((renderer (display:display-renderer display)))
        (if (= alpha 1)
            (ffi:render-geometry renderer (cffi:null-pointer) vertices count index-array
                                 (length indices))
            (ffi:call-with-blending
             renderer
             (lambda ()
               (ffi:render-geometry renderer (cffi:null-pointer) vertices count index-array
                                    (length indices)))))))))

(defun fill-box (display color x y width height radius)
  "Fill the rectangle X, Y, WIDTH, HEIGHT on DISPLAY with COLOR (see
translucent), its corners rounded by RADIUS."
  (if (and (zerop radius) (= 1 (color-alpha color)))
      (progn
        (set-color display color)
        (ffi:with-frect (rect x y width height)
          (ffi:render-fill-rect (display:display-renderer display) rect)))
      ;; A fan from the centre: point 0, then the outline.
      (let* ((outline (rounded-outline x y width height radius))
             (count (length outline)))
        (render-triangles display color
                          (cons (cons (+ x (/ width 2)) (+ y (/ height 2))) outline)
                          (loop :for i :from 1 :to count
                                :nconc (list 0 i (1+ (mod i count))))))))

(defun stroke-box (display color x y width height radius line-width)
  "Outline the rectangle X, Y, WIDTH, HEIGHT on DISPLAY with a line
LINE-WIDTH pixels wide inside its edge, in COLOR (see translucent), its
corners rounded by RADIUS."
  (if (zerop radius)
      (loop :for (rx ry rw rh) :in (list (list x y width line-width)
                                         (list x (- (+ y height) line-width) width line-width)
                                         (list x y line-width height)
                                         (list (- (+ x width) line-width) y line-width height))
            :do (fill-box display color rx ry rw rh 0))
      ;; A strip between the outer outline and the inner one.
      (let* ((outer (rounded-outline x y width height radius))
             (inner (rounded-outline (+ x line-width) (+ y line-width)
                                     (- width (* 2 line-width)) (- height (* 2 line-width))
                                     (max 0 (- radius line-width))))
             (count (length outer)))
        (render-triangles display color (append outer inner)
                          (loop :for i :below count
                                :for j := (mod (1+ i) count)
                                :nconc (list i j (+ count i) (+ count i) j (+ count j)))))))

(defun text-texture (cache display string font color)
  "Return the texture of STRING drawn in FONT and COLOR, with its width and
height, from CACHE or rendered now."
  (let* ((color (ensure-color color))
         ;; The font itself, not only its name: moving the window to a
         ;; monitor of another density, or changing the font, reopens the
         ;; fonts, and text drawn before must not keep the old ones' size.
         (font-pointer (display-font-of display font))
         (key (list string font (cffi:pointer-address font-pointer)
                    (lem:color-red color) (lem:color-green color) (lem:color-blue color)))
         (entry (gethash key (text-cache-entries cache))))
    (unless entry
      (let ((surface (ffi:render-text-blended font-pointer string
                                              (lem:color-red color)
                                              (lem:color-green color)
                                              (lem:color-blue color))))
        (setf entry
              (if surface
                  (unwind-protect
                       (list (ffi:create-texture-from-surface (display:display-renderer display)
                                                              surface)
                             (ffi:surface-width surface)
                             (ffi:surface-height surface)
                             0)
                    (ffi:destroy-surface surface))
                  (list nil 0 0 0))
              (gethash key (text-cache-entries cache)) entry)))
    (setf (fourth entry) (text-cache-frame cache))
    (values (first entry) (second entry) (third entry))))

(defun sweep-text-cache (cache)
  "Destroy the textures of the text CACHE's last frame did not draw, and
start a new frame."
  (let ((entries (text-cache-entries cache)))
    (maphash (lambda (key entry)
               (unless (eql (fourth entry) (text-cache-frame cache))
                 (when (first entry) (ffi:destroy-texture (first entry)))
                 (remhash key entries)))
             entries))
  (incf (text-cache-frame cache)))

(defun release-text-cache (cache)
  "Destroy every texture in CACHE.  Call it on the main thread when what
drew with it is gone."
  (incf (text-cache-frame cache))
  (sweep-text-cache cache))

(defun render-text (cache display command)
  (let ((element (ui:command-element command)))
    (multiple-value-bind (texture width height)
        (text-texture cache display (ui:element-text element) (ui:element-font element)
                      (or (ui:element-text-color element) (display:display-foreground-color display)))
      (when texture
        (destructuring-bind (top right bottom left) (ui:element-padding element)
          (declare (ignore right bottom top))
          (ffi:with-frect (rect (+ (ui:command-x command) left)
                                (+ (ui:command-y command)
                                   (floor (- (ui:command-height command) height) 2))
                                width height)
            (ffi:render-texture (display:display-renderer display) texture nil rect)))))))

(defun intersect (a b)
  "The intersection of rectangles A and B, (X Y WIDTH HEIGHT), or of A and
everything when B is NIL."
  (if (null b)
      a
      (destructuring-bind (ax ay aw ah) a
        (destructuring-bind (bx by bw bh) b
          (let ((x (max ax bx))
                (y (max ay by)))
            (list x y
                  (max 0 (- (min (+ ax aw) (+ bx bw)) x))
                  (max 0 (- (min (+ ay ah) (+ by bh)) y))))))))

(defun render-commands (cache display commands)
  "Draw COMMANDS on DISPLAY's current render target, keeping the textures of
their text in CACHE.  Call it on the main thread with the renderer held."
  (let ((clips '())
        (renderer (display:display-renderer display)))
    (dolist (command commands)
      (let ((element (ui:command-element command))
            (x (ui:command-x command))
            (y (ui:command-y command))
            (width (ui:command-width command))
            (height (ui:command-height command)))
        (ecase (ui:command-kind command)
          (:rectangle
           (fill-box display (ui:element-background element) x y width height
                     (ui:element-radius element)))
          (:border
           (stroke-box display (ui:element-border-color element) x y width height
                       (ui:element-radius element) (ui:element-border-width element)))
          (:text (render-text cache display command))
          (:scissor-start
           (push (intersect (list x y width height) (first clips)) clips)
           (apply #'ffi:set-render-clip-rect renderer (first clips)))
          (:scissor-end
           (pop clips)
           (apply #'ffi:set-render-clip-rect renderer (first clips))))))
    (when clips
      (ffi:set-render-clip-rect renderer))
    (sweep-text-cache cache)))

(defun make-ui-render-function (build)
  "Return a render function for a lem-sdl3/chrome surface that draws the
element tree BUILD returns.  BUILD is called every frame with the surface's
width and height in pixels and the display's scale (1, or 2 on a Retina
display), to multiply its sizes in points by."
  (let ((cache (make-text-cache)))
    (lambda (display width height)
      (let* ((scale (round (first (display:display-scale display))))
             (root (funcall build width height scale)))
        (render-commands cache display
                         (ui:layout root 0 0 width height
                                    (display-measure-function display)))))))
