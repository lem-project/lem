(defpackage :lem-stele/view
  (:use :cl
        :lem-core/display)
  (:export :run
           :run-column
           :run-width
           :run-string
           :run-foreground
           :run-background
           :run-bold
           :run-underline
           :run-cursor
           :run-font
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
           :view-modeline
           :view-cursor
           :resize-view
           :move-view
           :clear-view
           :object-width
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
;;; is one cell wide and one high (lem-if:get-char-width), as ncurses does.
;;; A color is a lem:color, or :foreground or :background for the display's
;;; colors, which the screen knows when it paints.

(defstruct (run (:constructor make-run (column width string foreground background
                                        &key bold underline cursor font)))
  "WIDTH cells from COLUMN filled with BACKGROUND, and STRING (or NIL for
none) drawn over them in FOREGROUND.  Proportional text (see FONT) makes
COLUMN and WIDTH fractions of cells.  UNDERLINE is NIL or the color of the
line under the text.  CURSOR is true when the run is the cursor.  FONT is
the font of STRING: NIL for the display's, :variable for the proportional
font, or the name of the file of an icon font (see lem:icon-value), whose
family has that name."
  (column 0 :type real)
  (width 0 :type real)
  (string nil)
  foreground
  background
  (bold nil)
  (underline nil)
  (cursor nil)
  (font nil))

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
   (modeline :initform '() :accessor view-modeline
             :documentation "The runs of the modeline, below the rows.")
   (cursor :initform nil :accessor view-cursor
           :documentation "Where the cursor was drawn last, (column . row) in the view."))
  (:documentation "The cells that a window of Lem shows, at X, Y on the display."))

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
  (let ((lines (make-array height :initial-element '())))
    (replace lines (view-lines view))
    (setf (view-width view) width
          (view-height view) height
          (view-lines view) lines)))

(defun move-view (view x y)
  "Put VIEW at the cell X, Y of the display."
  (setf (view-x view) x
        (view-y view) y))

(defun clear-view (view)
  "Forget everything VIEW showed."
  (fill (view-lines view) '())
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

;;; Drawing objects

(defun fill-run (column width background)
  "The run that fills WIDTH cells from COLUMN with BACKGROUND."
  (make-run column (max 0 width) nil :foreground background))

(defgeneric object-width (object)
  (:documentation "The cells that the drawing OBJECT takes on its row.")
  (:method ((object void-object)) 0)
  (:method ((object text-object))
    (lem:string-width (text-object-string object)))
  (:method ((object eol-cursor-object)) 0)
  (:method ((object extend-to-eol-object)) 0)
  (:method ((object line-end-object))
    (lem:string-width (text-object-string object)))
  (:method ((object variable-text-object))
    (variable-text-width (text-object-string object)))
  (:method ((object image-object)) 0))

(defun variable-text-width (string)
  "The cells that STRING takes in the proportional font: the sum of the
advances of its characters (see lem-if:char-pixel-width), as Lem measures
it to wrap the lines."
  (let ((implementation (lem:implementation)))
    (loop :for character :across string
          :sum (lem-if:char-pixel-width implementation character))))

(defun text-run (string attribute column defaults &optional font width)
  "The run of STRING drawn with ATTRIBUTE from COLUMN, in FONT (see RUN), WIDTH
cells wide (by default, those of STRING in the display's font).  DEFAULTS is
\(foreground . background), the colors where ATTRIBUTE says none."
  (let ((attribute (lem:ensure-attribute attribute nil)))
    (multiple-value-bind (foreground background)
        (attribute-colors attribute :foreground (car defaults) :background (cdr defaults))
      (make-run column
                (or width (lem:string-width string))
                string
                foreground
                background
                :bold (and attribute (lem:attribute-bold attribute))
                :underline (underline-color attribute foreground)
                :cursor (and attribute (lem:cursor-attribute-p attribute))
                :font font))))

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

(defun render-line (view x y objects)
  "Draw the row Y of VIEW: OBJECTS from the cell X, the window's background
after them.  What the row had left of X stays."
  (when (< -1 y (view-height view))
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
          :do (setf (aref (view-lines view) i) row))))
