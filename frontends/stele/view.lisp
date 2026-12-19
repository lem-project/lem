(defpackage :lem-stele/view
  (:use :cl
        :lem-core/display)
  (:shadow :object-width :object-height)
  (:export :run
           :run-column
           :run-width
           :run-string
           :run-foreground
           :run-background
           :run-bold
           :run-italic
           :run-underline
           :run-strike
           :run-cursor
           :run-font
           :run-scale
           :run-image
           :run-height
           :image
           :make-image
           :image-p
           :image-native
           :image-width
           :image-height
           :attribute-scale
           :view
           :create-view
           :view-window
           :view-kind
           :view-x
           :view-y
           :view-width
           :view-height
           :view-use-modeline
           :view-border
           :view-border-shape
           :view-lines
           :view-heights
           :view-modeline
           :view-cursor
           :resize-view
           :move-view
           :clear-view
           :object-width
           :object-height
           :render-line
           :render-modeline
           :clear-to-end-of-view
           :attribute-colors))
(in-package :lem-stele/view)

;;; The editor thread draws a view by giving its rows here; the screen
;;; (screen.lisp) paints them on the window's thread.  A row is a list of
;;; runs, made anew each time the row is drawn and never changed after, so
;;; the screen can keep the rows of a frame while the editor draws the next.
;;;
;;; Positions and widths are cells: the frontend tells Lem that a character
;;; is one cell wide and one high (lem-if:cell-width), as ncurses does.
;;; A color is a lem:color, or :foreground or :background for the display's
;;; colors, which the screen knows when it paints.
;;;
;;; Text whose attribute has :SCALE (a positive number: 2 is twice the size)
;;; is drawn that much larger: it takes SCALE times its cells, not rounded
;;; (Lem cuts text into objects where the cursor is and where the kind of
;;; characters changes: rounded widths would move the text after a cut), and
;;; (ceiling SCALE) rows.  An image object takes the cells of the :WIDTH and
;;; :HEIGHT of its attribute (see IMAGE).  A row that has them is that many
;;; rows high: it covers the rows under it, which Lem does not draw, and
;;; the text of the row stands on its bottom.

(defstruct (image (:constructor make-image (native width height)))
  "An image that a drawing object shows, the value :IMAGE of its attribute:
NATIVE, Clairn's image (clairn/platform), WIDTH x HEIGHT px.  The attribute's
:WIDTH and :HEIGHT are the cells it is drawn in (fractions of a cell), which
keep its shape when they are those of its px."
  native
  (width 0 :type real)
  (height 0 :type real))

(defstruct (run (:constructor make-run (column width string foreground background
                                        &key bold italic underline strike cursor font
                                             scale image (height 1))))
  "WIDTH cells from COLUMN filled with BACKGROUND, and STRING (or NIL for
none) drawn over them in FOREGROUND.  Proportional text (see FONT) and text
of other sizes (see SCALE) make COLUMN and WIDTH fractions of cells.
UNDERLINE and STRIKE are NIL or the color of the line under the text and
through it.  CURSOR is true when the run is the cursor.  FONT is the font of
STRING: NIL for the display's, :variable for the proportional font, or the
name of the file of an icon font (see lem:icon-value), whose family has that
name.  SCALE is the size of the text, NIL for the usual one.  IMAGE, an
IMAGE, is drawn over the run in place of STRING, HEIGHT rows high (a
fraction)."
  (column 0 :type real)
  (width 0 :type real)
  (string nil)
  foreground
  background
  (bold nil)
  (italic nil)
  (underline nil)
  (strike nil)
  (cursor nil)
  (font nil)
  (scale nil)
  (image nil)
  (height 1 :type real))

(defclass view ()
  ((window :initarg :window :reader view-window)
   (kind :initarg :kind :reader view-kind
         :documentation ":tile, :header or :floating.")
   (x :initarg :x :accessor view-x)
   (y :initarg :y :accessor view-y)
   (width :initarg :width :accessor view-width)
   (height :initarg :height :accessor view-height)
   (use-modeline :initarg :use-modeline :reader view-use-modeline)
   (border :initarg :border :reader view-border)
   (border-shape :initarg :border-shape :reader view-border-shape)
   (lines :initarg :lines :accessor view-lines
          :documentation "A simple-vector of the runs of each row.")
   (heights :accessor view-heights
            :documentation "A simple-vector of the rows that each row takes: more
than 1 for a row with larger text or an image, which covers the rows under it.")
   (modeline :initform '() :accessor view-modeline
             :documentation "The runs of the modeline, below the rows.")
   (cursor :initform nil :accessor view-cursor
           :documentation "Where the cursor was drawn last, (column . row) in the view."))
  (:documentation "The cells that a window of Lem shows, at X, Y on the display."))

(defmethod initialize-instance :after ((view view) &key)
  (setf (view-heights view) (make-array (view-height view) :initial-element 1)))

(defun window-kind (window)
  (cond ((or (lem:floating-window-p window)
             (lem:attached-window-p window))
         :floating)
        ((lem:header-window-p window)
         :header)
        (t
         :tile)))

(defun create-view (window x y width height use-modeline)
  "Return a new view of WINDOW, WIDTH x HEIGHT cells at X, Y, with a
modeline below when USE-MODELINE is true."
  (make-instance 'view
                 :window window
                 :kind (window-kind window)
                 :x x
                 :y y
                 :width width
                 :height height
                 :use-modeline use-modeline
                 :border (lem:window-border window)
                 :border-shape (and (lem:floating-window-p window)
                                    (lem:floating-window-border-shape window))
                 :lines (make-array height :initial-element '())))

(defun resize-view (view width height)
  "Make VIEW WIDTH x HEIGHT cells, keeping the rows it still has."
  (let ((lines (make-array height :initial-element '()))
        (heights (make-array height :initial-element 1)))
    (replace lines (view-lines view))
    (replace heights (view-heights view))
    (setf (view-width view) width
          (view-height view) height
          (view-lines view) lines
          (view-heights view) heights)))

(defun move-view (view x y)
  "Put VIEW at the cell X, Y of the display."
  (setf (view-x view) x
        (view-y view) y))

(defun clear-view (view)
  "Forget everything VIEW showed."
  (fill (view-lines view) '())
  (fill (view-heights view) 1)
  (setf (view-modeline view) '()))

;;; Colors

(defun ensure-color (value)
  "Return VALUE, a lem:color or the name of one, as a lem:color, or NIL."
  (typecase value
    (lem:color value)
    (string (lem:parse-color value))
    (otherwise nil)))

(defun window-background ()
  "The background of the window being drawn (an inactive or a floating
window may have its own), or :background."
  (or (ensure-color lem-if:*background-color-of-drawing-window*)
      :background))

(defun attribute-colors (attribute &key (foreground :foreground)
                                        (background (window-background)))
  "Return the foreground and the background that ATTRIBUTE (an attribute,
its name or NIL) draws with, FOREGROUND and BACKGROUND where it says none.
The cursor's glyph takes the background, over the cursor's color, as the
other frontends draw a box cursor."
  (let* ((attribute (lem:ensure-attribute attribute nil))
         (own-foreground (and attribute (ensure-color (lem:attribute-foreground attribute))))
         (own-background (and attribute (ensure-color (lem:attribute-background attribute)))))
    (cond ((null attribute)
           (values foreground background))
          ((lem:cursor-attribute-p attribute)
           (values background (or own-background foreground)))
          ((lem:attribute-reverse attribute)
           (values (or own-background background) (or own-foreground foreground)))
          (t
           (values (or own-foreground foreground) (or own-background background))))))

(defun underline-color (attribute foreground)
  "The color of the line under text drawn with ATTRIBUTE in FOREGROUND, or NIL."
  (let ((underline (and attribute (lem:attribute-underline attribute))))
    (and underline
         (or (ensure-color underline) foreground))))

(defun attribute-scale (attribute)
  "The :SCALE of ATTRIBUTE (an attribute, its name or NIL) as a rational, or
NIL for text of the usual size."
  (let* ((attribute (lem:ensure-attribute attribute nil))
         (scale (and attribute (lem:attribute-value attribute :scale))))
    (and (realp scale) (plusp scale) (/= scale 1) (rationalize scale))))

(defun scaled (width attribute)
  "WIDTH cells of text drawn with ATTRIBUTE, at its scale."
  (let ((scale (attribute-scale attribute)))
    (if scale (* width scale) width)))

(defun image-object-cells (object)
  "The cells (width and height, fractions) that the image OBJECT is drawn in."
  (values (or (image-object-width object) 1)
          (or (image-object-height object) 1)))

;;; Drawing objects

(defun fill-run (column width background)
  "The run that fills WIDTH cells from COLUMN with BACKGROUND."
  (make-run column (max 0 width) nil :foreground background))

(defgeneric object-width (object)
  (:documentation "The cells that the drawing OBJECT takes on its row.")
  (:method ((object void-object)) 0)
  (:method ((object text-object))
    (scaled (lem:string-width (text-object-string object))
            (text-object-attribute object)))
  (:method ((object eol-cursor-object)) 0)
  (:method ((object extend-to-eol-object)) 0)
  (:method ((object line-end-object))
    (lem:string-width (text-object-string object)))
  (:method ((object variable-text-object))
    (scaled (variable-text-width (text-object-string object))
            (text-object-attribute object)))
  (:method ((object image-object))
    (values (image-object-cells object))))

(defgeneric object-height (object)
  (:documentation "The rows that the drawing OBJECT takes.")
  (:method (object)
    (declare (ignore object))
    1)
  (:method ((object text-object))
    (let ((scale (attribute-scale (text-object-attribute object))))
      (if scale (max 1 (ceiling scale)) 1)))
  (:method ((object line-end-object))
    1)
  (:method ((object image-object))
    (max 1 (ceiling (nth-value 1 (image-object-cells object))))))

(defun variable-text-width (string)
  "The cells that STRING takes in the proportional font: the sum of the
advances of its characters (see lem-if:char-pixel-width), as Lem measures
it to wrap the lines."
  (let ((implementation (lem:implementation)))
    (loop :for character :across string
          :sum (lem-if:char-pixel-width implementation character))))

(defun text-run (string attribute column defaults &optional font width)
  "The run of STRING drawn with ATTRIBUTE from COLUMN, in FONT (see RUN), WIDTH
cells wide (by default, those of STRING in the display's font, at the
attribute's scale).  DEFAULTS is (foreground . background), the colors
where ATTRIBUTE says none."
  (let ((attribute (lem:ensure-attribute attribute nil)))
    (multiple-value-bind (foreground background)
        (attribute-colors attribute :foreground (car defaults) :background (cdr defaults))
      (make-run column
                (or width (scaled (lem:string-width string) attribute))
                string
                foreground
                background
                :bold (and attribute (lem:attribute-bold attribute))
                :italic (and attribute (lem:attribute-italic attribute))
                :underline (underline-color attribute foreground)
                :strike (and attribute (lem:attribute-strikethrough attribute) foreground)
                :cursor (and attribute (lem:cursor-attribute-p attribute))
                :font font
                :scale (attribute-scale attribute)))))

(defgeneric object-runs (object column view defaults)
  (:documentation "The runs that draw the drawing OBJECT from COLUMN of a row
of VIEW.  DEFAULTS is (foreground . background), the colors of what says none.")
  (:method (object column view defaults)
    (declare (ignore object column view defaults))
    '()))

(defmethod object-runs ((object text-object) column view defaults)
  (declare (ignore view))
  (list (text-run (text-object-string object) (text-object-attribute object) column defaults)))

(defmethod object-runs ((object variable-text-object) column view defaults)
  (declare (ignore view))
  (list (text-run (text-object-string object) (text-object-attribute object) column defaults
                  :variable (object-width object))))

(defmethod object-runs ((object image-object) column view defaults)
  (declare (ignore view))
  (let ((attribute (lem:ensure-attribute (image-object-attribute object) nil))
        (image (image-object-image object)))
    (multiple-value-bind (width height) (image-object-cells object)
      (multiple-value-bind (foreground background)
          (attribute-colors attribute :foreground (car defaults) :background (cdr defaults))
        (list (make-run column width nil foreground background
                        :cursor (and attribute (lem:cursor-attribute-p attribute))
                        :image (and (image-p image) image)
                        :height height))))))

(defmethod object-runs ((object icon-object) column view defaults)
  (declare (ignore view))
  (let ((string (text-object-string object)))
    (list (text-run string (text-object-attribute object) column defaults
                    (lem:icon-value (char-code (char string 0)) :font)))))

(defmethod object-runs ((object eol-cursor-object) column view defaults)
  (declare (ignore view defaults))
  (list (make-run column 1 nil :foreground
                  (or (ensure-color (eol-cursor-object-color object)) :foreground)
                  :cursor t)))

(defmethod object-runs ((object extend-to-eol-object) column view defaults)
  (declare (ignore defaults))
  (let ((width (- (view-width view) column)))
    (when (< 0 width)
      (list (fill-run column width (or (ensure-color (extend-to-eol-object-color object))
                                       (window-background)))))))

(defmethod object-runs ((object line-end-object) column view defaults)
  (declare (ignore view))
  (list (text-run (text-object-string object)
                  (text-object-attribute object)
                  (+ column (line-end-object-offset object))
                  defaults)))

(defun objects-runs (objects column view defaults)
  "The runs of OBJECTS drawn one after another from COLUMN."
  (loop :for object :in objects
        :nconc (object-runs object column view defaults)
        :do (incf column (object-width object))))

;;; The rows

(defun render-line (view x y objects &optional (height 1))
  "Draw the row Y of VIEW, HEIGHT rows high: OBJECTS from the cell X, the
window's background after them.  What the row had left of X stays."
  (when (< -1 y (view-height view))
    (setf (aref (view-heights view) y) (max 1 height))
    (let* ((background (window-background))
           (runs (objects-runs objects x view (cons :foreground background)))
           (cursor (find-if #'run-cursor runs)))
      ;; Lem leaves it to the frontend to know where it drew the cursor.
      (when cursor
        (setf (view-cursor view) (cons (run-column cursor) y)))
      (setf (aref (view-lines view) y)
            (append (remove-if-not (lambda (run) (< (run-column run) x))
                                   (aref (view-lines view) y))
                    (list (fill-run x (- (view-width view) x) background))
                    runs)))))

(defun render-modeline (view left-objects right-objects default-attribute)
  "Draw the modeline of VIEW: LEFT-OBJECTS from its left edge, RIGHT-OBJECTS
ending at its right edge, over the colors of DEFAULT-ATTRIBUTE."
  (multiple-value-bind (foreground background)
      (attribute-colors default-attribute :background :background)
    (let ((defaults (cons foreground background))
          (right-width (loop :for object :in right-objects
                             :sum (object-width object))))
      (setf (view-modeline view)
            (append (list (fill-run 0 (view-width view) background))
                    (objects-runs left-objects 0 view defaults)
                    (objects-runs right-objects
                                  (max 0 (- (view-width view) right-width))
                                  view
                                  defaults))))))

(defun clear-to-end-of-view (view y)
  "Clear the rows of VIEW from Y to its bottom to the window's background."
  (let ((row (list (fill-run 0 (view-width view) (window-background)))))
    (loop :for i :from (max 0 y) :below (view-height view)
          :do (setf (aref (view-lines view) i) row
                    (aref (view-heights view) i) 1))))
