(defpackage :lem-sdl3/ui-layout
  (:use :cl)
  (:export :element
           :text-element
           :element-id
           :element-text
           :element-font
           :element-text-color
           :element-padding
           :element-background
           :element-border-color
           :element-border-width
           :element-radius
           :element-children
           :element-x
           :element-y
           :element-width
           :element-height
           :layout
           :command
           :command-kind
           :command-x
           :command-y
           :command-width
           :command-height
           :command-element
           :element-box
           :element-on-click
           :element-at
           :elements-in-draw-order)
  (:documentation "A layout engine for UI chrome, after Clay
(https://github.com/nicbarker/clay): a tree of elements, each sized to fit
its contents, to a fixed size, to a percentage of its parent or to grow into
the room left, is laid out into a flat list of render commands.  It knows
nothing of SDL: text is measured by a function given to layout."))
(in-package :lem-sdl3/ui-layout)

(defstruct (element (:constructor %make-element))
  "A box of UI chrome.  Sizes along each axis are :FIT (its contents),
:GROW (its contents, then a share of the room its parent has left),
a number of pixels, or (:PERCENT FRACTION) of its parent's inside."
  (id nil)
  (direction :row :type (member :row :column))
  (width-sizing :fit)
  (height-sizing :fit)
  (padding (list 0 0 0 0) :type list)
  (gap 0 :type real)
  (align-x :start :type (member :start :center :end))
  (align-y :start :type (member :start :center :end))
  (background nil)
  (border-color nil)
  (border-width 0 :type real)
  (radius 0 :type real)
  (clip nil)
  (floating nil :type list)
  (on-click nil)
  (text nil)
  (font :ui)
  (text-color nil)
  (children '() :type list)
  ;; Computed by layout.
  (fit-width 0)
  (fit-height 0)
  (x 0)
  (y 0)
  (width 0)
  (height 0))

(defstruct (command (:constructor make-command (kind x y width height element)))
  "What to draw: KIND is :RECTANGLE, :TEXT, :BORDER, :SCISSOR-START or
:SCISSOR-END, at a rectangle of whole pixels, with ELEMENT's colors, text and
radius."
  kind x y width height element)

(defun normalize-padding (padding)
  "PADDING as (TOP RIGHT BOTTOM LEFT), from a number for all four sides,
(VERTICAL HORIZONTAL) or the four."
  (etypecase padding
    (real (list padding padding padding padding))
    (list (ecase (length padding)
            (2 (list (first padding) (second padding) (first padding) (second padding)))
            (4 padding)))))

(defun element (&key id (direction :row) (width :fit) (height :fit) (padding 0) (gap 0)
                     (align-x :start) (align-y :start) background border-color
                     (border-width 0) (radius 0) clip floating on-click children)
  "Make a box laying CHILDREN out in a row or a column (DIRECTION), GAP
pixels apart, inside PADDING (see normalize-padding).  WIDTH and HEIGHT size
it (see the element structure); ALIGN-X and ALIGN-Y place its children
inside it.  BACKGROUND, BORDER-COLOR and the border's width are lem colors
and pixels; RADIUS rounds its corners; CLIP cuts its children off at its
edges.  FLOATING, a plist (:ATTACH POINT :OFFSET-X X :OFFSET-Y Y), takes it
out of its parent's flow and puts it over the rest, with its POINT (such as
:CENTER or :TOP-RIGHT) on its parent's same point.  ID names it for the
caller, as in element-at; ON-CLICK is a function of no arguments a click
on it calls (see lem-sdl3/ui-surface)."
  (%make-element :id id :direction direction :width-sizing width :height-sizing height
                 :padding (normalize-padding padding) :gap gap
                 :align-x align-x :align-y align-y :background background
                 :border-color border-color :border-width border-width :radius radius
                 :clip clip :floating floating :on-click on-click
                 :children (remove nil children)))

(defun text-element (string &key id (font :ui) color background (padding 0))
  "Make a line of text STRING in FONT (a name the measure and render
functions know, such as :UI) and COLOR, as big as the text plus PADDING."
  (%make-element :id id :text string :font font :text-color color
                 :background background :padding (normalize-padding padding)))

(defun axis-sizing (element axis)
  (if (eq axis :x) (element-width-sizing element) (element-height-sizing element)))

(defun axis-padding (element axis)
  "ELEMENT's padding before and after its contents along AXIS, summed."
  (destructuring-bind (top right bottom left) (element-padding element)
    (if (eq axis :x) (+ left right) (+ top bottom))))

(defun main-axis-p (element axis)
  (eq axis (if (eq (element-direction element) :row) :x :y)))

(defun flow-children (element)
  (remove-if #'element-floating (element-children element)))

(defun fit-size (element axis)
  (if (eq axis :x) (element-fit-width element) (element-fit-height element)))

(defun compute-fit-sizes (element measure)
  "Set the fit size of ELEMENT and every element in it, bottom up: the room
its contents take, or its fixed size.  MEASURE is called with a string and a
font and returns the text's width and height."
  (mapc (lambda (child) (compute-fit-sizes child measure)) (element-children element))
  (multiple-value-bind (text-width text-height)
      (if (element-text element)
          (funcall measure (element-text element) (element-font element))
          (values 0 0))
    (flet ((content (axis)
             (let ((children (flow-children element)))
               (cond ((element-text element) (if (eq axis :x) text-width text-height))
                     ((null children) 0)
                     ((main-axis-p element axis)
                      (+ (reduce #'+ children :key (lambda (child) (fit-size child axis)))
                         (* (element-gap element) (1- (length children)))))
                     (t (reduce #'max children :key (lambda (child) (fit-size child axis))))))))
      (flet ((fit (axis)
               (let ((sizing (axis-sizing element axis)))
                 (if (realp sizing)
                     sizing
                     (+ (content axis) (axis-padding element axis))))))
        (setf (element-fit-width element) (fit :x)
              (element-fit-height element) (fit :y))))))

(defun base-size (child axis room)
  "CHILD's size along AXIS in a parent whose inside is ROOM, before any
growing."
  (let ((sizing (axis-sizing child axis)))
    (cond ((realp sizing) sizing)
          ((and (consp sizing) (eq (first sizing) :percent)) (* (second sizing) room))
          (t (fit-size child axis)))))

(defun grow-sizes (sizes extra)
  "Share EXTRA pixels among growing children of SIZES, smallest first, as
Clay does: the smallest grow until they reach the next size up, so the room
evens them out before it makes any one bigger.  Return the new sizes, in
the same order."
  (let ((sizes (copy-list sizes)))
    (loop :while (and (plusp extra) sizes)
          :do (let* ((smallest (reduce #'min sizes))
                     (count (count smallest sizes))
                     (larger (remove-if-not (lambda (size) (> size smallest)) sizes))
                     (next (if larger
                               (reduce #'min larger)
                               (+ smallest (/ extra count))))
                     (step (min (- next smallest) (/ extra count))))
                (setf sizes (mapcar (lambda (size) (if (= size smallest) (+ size step) size))
                                    sizes))
                (decf extra (* step count))))
    sizes))

(defun set-size (element axis size)
  (if (eq axis :x)
      (setf (element-width element) size)
      (setf (element-height element) size)))

(defun element-size (element axis)
  (if (eq axis :x) (element-width element) (element-height element)))

(defun resolve-sizes (element axis size)
  "Give ELEMENT SIZE along AXIS, then its children theirs, top down."
  (set-size element axis size)
  (let* ((room (max 0 (- size (axis-padding element axis))))
         (flow (flow-children element)))
    (if (main-axis-p element axis)
        (let* ((sizes (mapcar (lambda (child) (base-size child axis room)) flow))
               (growing (loop :for child :in flow
                              :for size :in sizes
                              :when (eq :grow (axis-sizing child axis)) :collect size))
               (extra (- room
                         (reduce #'+ sizes)
                         (* (element-gap element) (max 0 (1- (length flow))))))
               (grown (grow-sizes growing extra)))
          (loop :for child :in flow
                :for size :in sizes
                :do (resolve-sizes child axis
                                   (if (eq :grow (axis-sizing child axis))
                                       (pop grown)
                                       size))))
        (dolist (child flow)
          (resolve-sizes child axis (cross-size child axis room)))))
  (dolist (child (element-children element))
    (when (element-floating child)
      (resolve-sizes child axis (cross-size child axis (element-size element axis))))))

(defun cross-size (child axis room)
  "CHILD's size along AXIS when that is not its parent's direction, in a
parent whose inside is ROOM: growing fills it."
  (if (eq :grow (axis-sizing child axis))
      (max room (fit-size child axis))
      (base-size child axis room)))

(defun align-offset (align free)
  (ecase align
    (:start 0)
    (:center (/ free 2))
    (:end free)))

(defun attach-offset (point axis free)
  "How far along AXIS a floating element whose POINT is on its parent's
same point sits from its parent's start, FREE being the difference of their
sizes."
  (let ((name (symbol-name point)))
    (cond ((search (if (eq axis :x) "LEFT" "TOP") name) 0)
          ((search (if (eq axis :x) "RIGHT" "BOTTOM") name) free)
          (t (/ free 2)))))

(defun place (element x y)
  "Put ELEMENT at X, Y and its children inside it."
  (setf (element-x element) x
        (element-y element) y)
  (destructuring-bind (top right bottom left) (element-padding element)
    (let* ((flow (flow-children element))
           (row (eq (element-direction element) :row))
           (inside-width (- (element-width element) left right))
           (inside-height (- (element-height element) top bottom))
           (used (+ (reduce #'+ flow :key (lambda (child)
                                            (element-size child (if row :x :y))))
                    (* (element-gap element) (max 0 (1- (length flow))))))
           (position (align-offset (if row (element-align-x element) (element-align-y element))
                                   (- (if row inside-width inside-height) used))))
      (dolist (child flow)
        (if row
            (place child
                   (+ x left position)
                   (+ y top (align-offset (element-align-y element)
                                          (- inside-height (element-height child)))))
            (place child
                   (+ x left (align-offset (element-align-x element)
                                           (- inside-width (element-width child))))
                   (+ y top position)))
        (incf position (+ (element-size child (if row :x :y)) (element-gap element))))))
  (dolist (child (element-children element))
    (alexandria:when-let ((floating (element-floating child)))
      (let ((point (getf floating :attach :center)))
        (place child
               (+ x (getf floating :offset-x 0)
                  (attach-offset point :x (- (element-width element) (element-width child))))
               (+ y (getf floating :offset-y 0)
                  (attach-offset point :y (- (element-height element) (element-height child)))))))))

(defun element-box (element)
  "Return ELEMENT's laid-out rectangle in whole pixels, as values X, Y,
WIDTH and HEIGHT.  The edges are rounded, not the size, so neighbours meet
without a gap."
  (let ((x (round (element-x element)))
        (y (round (element-y element))))
    (values x y
            (- (round (+ (element-x element) (element-width element))) x)
            (- (round (+ (element-y element) (element-height element))) y))))

(defun element-command (kind element)
  (multiple-value-call #'make-command kind (element-box element) element))

(defun element-commands (element floating)
  "Return the commands drawing ELEMENT and what flows in it, in order, and
add the floating elements in it to the end of the list in the cons FLOATING,
to be drawn over everything, in order, after."
  (let ((commands '()))
    (flet ((emit (kind) (push (element-command kind element) commands)))
      (when (element-background element) (emit :rectangle))
      (when (element-text element) (emit :text))
      (when (element-clip element) (emit :scissor-start))
      (dolist (child (element-children element))
        (if (element-floating child)
            (setf (car floating) (append (car floating) (list child)))
            (setf commands (revappend (element-commands child floating) commands))))
      (when (element-clip element) (emit :scissor-end))
      (when (and (element-border-color element) (plusp (element-border-width element)))
        (emit :border)))
    (nreverse commands)))

(defun layout (root x y width height measure)
  "Lay ROOT out in the rectangle X, Y, WIDTH, HEIGHT, as a child of a box
that size, and return the render commands drawing it, back to front.
MEASURE is called with a string and a font name and returns the width and
height the text takes."
  (compute-fit-sizes root measure)
  (resolve-sizes root :x (cross-size root :x width))
  (resolve-sizes root :y (cross-size root :y height))
  (place root x y)
  (let* ((floating (list '()))
         (commands (element-commands root floating)))
    (loop :while (car floating)
          :do (let ((element (pop (car floating))))
                (setf commands (append commands (element-commands element floating)))))
    commands))

(defun elements-in-draw-order (root)
  "ROOT and every element in it, in the order layout draws them: each
before what is in it, and floating elements after all the rest."
  (let ((floating (list root))
        (elements '()))
    (labels ((walk (element)
               (push element elements)
               (dolist (child (element-children element))
                 (if (element-floating child)
                     (setf floating (append floating (list child)))
                     (walk child)))))
      (loop :while floating
            :do (walk (pop floating))))
    (nreverse elements)))

(defun element-at (root x y)
  "Return the element with an id drawn last under X, Y in ROOT, as laid out:
the innermost, or a floating one over the rest.  Elements without an id let
the point through to the element under them."
  (find-if (lambda (element)
             (and (element-id element)
                  (multiple-value-bind (left top width height) (element-box element)
                    (and (<= left x) (< x (+ left width))
                         (<= top y) (< y (+ top height))))))
           (reverse (elements-in-draw-order root))))
