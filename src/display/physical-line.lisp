(in-package :lem-core)

(defvar *line-wrap* nil)

(defclass drawing-object ()
  ;; where `object-width' caches its result. `width' is left free for subclasses like `image-object'.
  ((occupied-width :initform nil :accessor drawing-object-width)
   ;; the range (x . y) in the original buffer that this item corresponds to.
   (source :initarg :source :initform nil :accessor drawing-object-source)))

(defclass void-object (drawing-object) ())

;; from a `logical-virtual-line-break', consumed while splitting a line into rows, so it never reaches a
;; frontend.
(defclass virtual-line-break-object (void-object) ())

(defclass text-object (drawing-object)
  ((surface :initarg :surface :initform nil :accessor text-object-surface)
   (string :initarg :string :reader text-object-string)
   (attribute :initarg :attribute :reader text-object-attribute)
   (type :initarg :type :reader text-object-type)
   (within-cursor :initform nil :initarg :within-cursor :reader text-object-within-cursor-p)))

(defclass control-character-object (text-object) ())

(defclass icon-object (text-object) ())
(defclass folder-object (text-object) ())
(defclass emoji-object (text-object) ())
(defclass variable-text-object (text-object) ()
  (:documentation "Text drawn in a proportional font, its width the sum of
lem-if:char-pixel-width of its characters."))

(defclass eol-cursor-object (drawing-object)
  ((color :initarg :color
          :reader eol-cursor-object-color)
   (attribute :initarg :attribute
              :reader eol-cursor-object-attribute)
   (true-cursor-p :initarg :true-cursor-p
                  :initform nil
                  :reader eol-cursor-object-true-cursor-p)))

(defclass extend-to-eol-object (drawing-object)
  ((color :initarg :color
          :reader extend-to-eol-object-color)))

(defclass line-end-object (text-object)
  ((offset :initarg :offset
           :reader line-end-object-offset)))

(defclass image-object (drawing-object)
  ((image :initarg :image :reader image-object-image)
   ;; the size the image is drawn at, in pixels, or NIL for its natural one.
   (width :initarg :width :reader image-object-width)
   (height :initarg :height :reader image-object-height)
   (attribute :initarg :attribute :reader image-object-attribute)
   ;; columns of the line the image accounts for, so a click can be turned back into a position.
   (columns :initarg :columns
            :initform 1
            :reader image-object-columns)
   ;; how much of the width may be shown, or NIL for all of it. see `crop-image-object'.
   (visible-width :initarg :visible-width
                  :initform nil
                  :reader image-object-visible-width)))

(defstruct (placement (:constructor make-placement (object x top)))
  "Where one drawing object goes, top-left corner at (X, TOP), in the frontend's units.
TOP is the row's baseline minus this object's ascent, so objects of different heights hang from one
baseline instead of sharing a top edge."
  object
  x
  top)

(defstruct row
  "One screen row, laid out by `layout-row' and ready for a frontend to draw.
TOP/HEIGHT already account for every object on the row, including one taller than a line of text.
A frontend should size the row from these fields rather than re-deriving its extent from any
single object's own height."
  top
  height
  ;; needed by a frontend that draws a text-object letter by letter, to put each letter on it.
  baseline
  ;; Original runs for frontends that position their own glyphs.
  objects
  right-objects
  ;; where each object goes, its own x and top.
  placements
  ;; from an `extend-to-eol-object', if the row holds one. A frontend paints FILL-COLOR first,
  ;; before any of the row's objects, over the rectangle from FILL-X to the right edge and down
  ;; the row's full height. NIL FILL-COLOR means nothing to paint.
  fill-x
  fill-color)

(defstruct screen-row
  "One drawn row of a window, recorded as it was drawn."
  ;; which buffer line this row's logical line starts on.
  line-number
  ;; this row's index within its line. a break in virtual text starts a row without advancing it.
  wrap-index
  ;; how much of the row's left edge the left area took
  left-width
  ;; as `layout-row' laid it out and the frontend drew it, so a pixel position can be read back
  ;; against what is on screen rather than derived a second time.
  row)

(defun window-view-width (window)
  (lem-if:view-width (implementation) (window-view window)))

(defun window-view-height (window)
  (lem-if:view-height (implementation) (window-view window)))

(defun drawing-cache (window)
  (window-parameter window 'redrawing-cache))

(defun (setf drawing-cache) (value window)
  (setf (window-parameter window 'redrawing-cache) value))

(defmethod print-object ((drawing-object text-object) stream)
  (print-unreadable-object (drawing-object stream :type t)
    (format stream
            "~S ~S"
            (text-object-string drawing-object)
            (text-object-attribute drawing-object))))

(defun image-object-ascent (object height)
  "How much of OBJECT's image, drawn HEIGHT tall, sits above the text baseline.
Taken from the object's `:ascent' attribute: a percentage of HEIGHT, 50 by default. `:center'
instead puts the middle of the image on the middle of a line of text."
  ;; attribute-value* rather than attribute-value: an object's attribute may be a name, as
  ;; `attribute-image' above it allows.
  (let ((ascent (or (attribute-value* (image-object-attribute object) :ascent)
                    50)))
    (if (eq ascent :center)
        (multiple-value-bind (text-ascent text-height) (text-row-metrics)
          (round (+ (/ height 2) (- text-ascent (/ text-height 2)))))
        (round (* height (/ (max 0 (min 100 ascent)) 100))))))

(defun image-draw-width (implementation object)
  "Pixel width OBJECT's image is drawn at.
:width on the object is a pixel count. An image carrying none is drawn at its natural size if the
frontend can report one (`lem-if:image-natural-size'), otherwise one cell wide."
  (or (image-object-width object)
      (nth-value 0 (lem-if:image-natural-size implementation (image-object-image object)))
      (lem-if:cell-width implementation)))

(defun image-draw-height (implementation object)
  "Pixel height OBJECT's image is drawn at, as `image-draw-width' on the other axis."
  (or (image-object-height object)
      (nth-value 1 (lem-if:image-natural-size implementation (image-object-image object)))
      (lem-if:cell-height implementation)))

(defmethod lem-if:object-width (implementation (drawing-object void-object))
  0)

(defmethod lem-if:object-width (implementation (drawing-object text-object))
  (* (string-width (text-object-string drawing-object))
     (lem-if:cell-width implementation)))

(defmethod lem-if:object-width (implementation (drawing-object eol-cursor-object))
  0)

(defmethod lem-if:object-width (implementation (drawing-object extend-to-eol-object))
  0)

(defmethod lem-if:object-width (implementation (drawing-object image-object))
  ;; a cropped image occupies only what it was cropped to, see `crop-image-object'.
  (let ((width (image-draw-width implementation drawing-object)))
    (alexandria:if-let ((visible (image-object-visible-width drawing-object)))
      (min width visible)
      width)))

(defmethod lem-if:object-height (implementation (drawing-object drawing-object))
  (lem-if:cell-height implementation))

(defmethod lem-if:object-height (implementation (drawing-object image-object))
  (image-draw-height implementation drawing-object))

(defmethod lem-if:object-ascent (implementation (drawing-object drawing-object))
  ;; anything drawn in the editor's font shares that font's baseline, the cell ascent, when the
  ;; frontend reports one.
  (multiple-value-bind (cell-width cell-height cell-ascent)
      (lem-if:cell-pixel-size implementation)
    (declare (ignore cell-width cell-height))
    (or cell-ascent (lem-if:object-height implementation drawing-object))))

(defmethod lem-if:object-ascent (implementation (drawing-object image-object))
  (image-object-ascent drawing-object (lem-if:object-height implementation drawing-object)))

(defun crop-image-object (object width)
  "A copy of OBJECT allowed to occupy only WIDTH, in the units `object-width' counts in."
  (make-instance 'image-object
                 :image (image-object-image object)
                 :width (image-object-width object)
                 :height (image-object-height object)
                 :attribute (image-object-attribute object)
                 :source (drawing-object-source object)
                 :columns (image-object-columns object)
                 :visible-width (alexandria:if-let ((visible (image-object-visible-width object)))
                                  (min width visible)
                                  width)))

(defmethod cursor-object-p (drawing-object)
  nil)

(defmethod cursor-object-p ((drawing-object text-object))
  (text-object-within-cursor-p drawing-object))

(defmethod cursor-object-p ((drawing-object eol-cursor-object))
  t)

(defgeneric drawing-object-equal (drawing-object-1 drawing-object-2))

(defmethod drawing-object-equal (drawing-object-1 drawing-object-2)
  nil)

(defmethod drawing-object-equal ((drawing-object-1 void-object) (drawing-object-2 void-object))
  t)

(defmethod drawing-object-equal ((drawing-object-1 text-object) (drawing-object-2 text-object))
  (and (equal (text-object-string drawing-object-1)
              (text-object-string drawing-object-2))
       (attribute-equal (text-object-attribute drawing-object-1)
                        (text-object-attribute drawing-object-2))
       (eq (text-object-type drawing-object-1)
           (text-object-type drawing-object-2))
       (eq (text-object-within-cursor-p drawing-object-1)
           (text-object-within-cursor-p drawing-object-2))))

(defmethod drawing-object-equal ((drawing-object-1 eol-cursor-object) (drawing-object-2 eol-cursor-object))
  (and (equal (eol-cursor-object-color drawing-object-1)
              (eol-cursor-object-color drawing-object-2))
       (eq (not (null (eol-cursor-object-true-cursor-p drawing-object-1)))
           (not (null (eol-cursor-object-true-cursor-p drawing-object-2))))))

(defmethod drawing-object-equal ((drawing-object-1 extend-to-eol-object) (drawing-object-2 extend-to-eol-object))
  (equal (extend-to-eol-object-color drawing-object-1)
         (extend-to-eol-object-color drawing-object-2)))

(defmethod drawing-object-equal ((drawing-object-1 line-end-object) (drawing-object-2 line-end-object))
  (and (call-next-method)
       (equal (line-end-object-offset drawing-object-1)
              (line-end-object-offset drawing-object-2))))

(defmethod drawing-object-equal ((drawing-object-1 image-object) (drawing-object-2 image-object))
  (and (eq (image-object-image drawing-object-1) (image-object-image drawing-object-2))
       (equal (image-object-width drawing-object-1) (image-object-width drawing-object-2))
       (equal (image-object-height drawing-object-1) (image-object-height drawing-object-2))
       ;; the cursor landing on the image changes its attribute and nothing else
       (attribute-equal (image-object-attribute drawing-object-1)
                        (image-object-attribute drawing-object-2))
       ;; a differently cropped image draws differently, so the cached row must not be reused
       (equal (image-object-visible-width drawing-object-1)
              (image-object-visible-width drawing-object-2))))

(defgeneric drawing-object-mergable-p (drawing-object-1 drawing-object-2))

(defmethod drawing-object-mergable-p (drawing-object-1 drawing-object-2)
  nil)

(defmethod drawing-object-mergable-p ((drawing-object-1 void-object) (drawing-object-2 void-object))
  t)

(defmethod drawing-object-mergable-p ((drawing-object-1 text-object) (drawing-object-2 text-object))
  (and (attribute-equal (text-object-attribute drawing-object-1)
                        (text-object-attribute drawing-object-2))
       (eq (text-object-type drawing-object-1)
           (text-object-type drawing-object-2))
       (eq (text-object-within-cursor-p drawing-object-1)
           (text-object-within-cursor-p drawing-object-2))
       ;; merging must keep the source mapping correct.
       (let ((s1 (drawing-object-source drawing-object-1))
             (s2 (drawing-object-source drawing-object-2)))
         (cond ((and (null s1)
                     (null s2))
                t)
               ((or (null s1)
                    (null s2))
                nil)
               (t (and (eql (cdr s1) (car s2))
                       (= (length (text-object-string drawing-object-1))
                          (- (cdr s1) (car s1)))
                       (= (length (text-object-string drawing-object-2))
                          (- (cdr s2) (car s2)))))))))

(defmethod drawing-object-mergable-p ((drawing-object-1 eol-cursor-object) (drawing-object-2 eol-cursor-object))
  (and (equal (eol-cursor-object-color drawing-object-1)
              (eol-cursor-object-color drawing-object-2))
       (eq (not (null (eol-cursor-object-true-cursor-p drawing-object-1)))
           (not (null (eol-cursor-object-true-cursor-p drawing-object-2))))))

(defmethod drawing-object-mergable-p ((drawing-object-1 extend-to-eol-object) (drawing-object-2 extend-to-eol-object))
  (equal (extend-to-eol-object-color drawing-object-1)
         (extend-to-eol-object-color drawing-object-2)))

(defmethod drawing-object-mergable-p ((drawing-object-1 line-end-object) (drawing-object-2 line-end-object))
  (and (call-next-method)
       (equal (line-end-object-offset drawing-object-1)
              (line-end-object-offset drawing-object-2))))

(defgeneric drawing-object-merge (drawing-object-1 drawing-object-2))

(defmethod drawing-object-merge ((drawing-object-1 void-object) (drawing-object-2 void-object))
  drawing-object-1)

(defmethod drawing-object-merge ((drawing-object-1 text-object) (drawing-object-2 text-object))
  ;; Destructive merge: mutate drawing-object-1 in place to avoid allocating
  ;; a new CLOS instance.  Safe because reduce-list discards the originals.
  (setf (slot-value drawing-object-1 'string)
        (str:concat (text-object-string drawing-object-1)
                    (text-object-string drawing-object-2)))
  (let ((s1 (drawing-object-source drawing-object-1))
        (s2 (drawing-object-source drawing-object-2)))
    (setf (drawing-object-source drawing-object-1)
          (when (and s1 s2)
            (cons (car s1) (cdr s2)))))
  ;; Reset cached width and surface since string changed.  The surface is the
  ;; frontend-rendered glyph bitmap; leaving the pre-merge surface in place
  ;; makes draw-time render only the original (shorter) string and drop the
  ;; rest of the merged run.
  (setf (drawing-object-width drawing-object-1) nil)
  (setf (text-object-surface drawing-object-1) nil)
  drawing-object-1)

(defmethod drawing-object-merge ((drawing-object-1 eol-cursor-object) (drawing-object-2 eol-cursor-object))
  drawing-object-1)

(defmethod drawing-object-merge ((drawing-object-1 extend-to-eol-object) (drawing-object-2 extend-to-eol-object))
  drawing-object-1)

(defmethod drawing-object-merge ((drawing-object-1 line-end-object) (drawing-object-2 line-end-object))
  ;; Destructive merge: mutate in place like text-object
  (setf (slot-value drawing-object-1 'string)
        (str:concat (text-object-string drawing-object-1)
                    (text-object-string drawing-object-2)))
  (let ((s1 (drawing-object-source drawing-object-1))
        (s2 (drawing-object-source drawing-object-2)))
    (setf (drawing-object-source drawing-object-1)
          (when (and s1 s2)
            (cons (car s1)
                  (cdr s2)))))
  (setf (drawing-object-width drawing-object-1) nil)
  (setf (text-object-surface drawing-object-1) nil)
  drawing-object-1)

(defmethod drawing-object-merge ((drawing-object-1 image-object) (drawing-object-2 image-object))
  drawing-object-1)



(defun object-width (drawing-object)
  (or (drawing-object-width drawing-object)
      (setf (drawing-object-width drawing-object)
            (lem-if:object-width (implementation) drawing-object))))

(defun object-height (drawing-object)
  (lem-if:object-height (implementation) drawing-object))

(defun object-ascent (drawing-object)
  "Return the distance from the top of DRAWING-OBJECT to the text baseline,
in the same units as `object-height'. Row layout uses this distance to align
objects of different heights on a shared baseline."
  (lem-if:object-ascent (implementation) drawing-object))

(defgeneric object-columns (drawing-object)
  (:documentation "How many columns of the line DRAWING-OBJECT accounts for.
Not its width in pixels (`object-width'): an image can account for one column and be hundreds of
pixels wide.")
  (:method (drawing-object) 0)
  (:method ((drawing-object text-object))
    (string-width (text-object-string drawing-object)))
  ;; drawn past the end of the line, so it accounts for nothing on it.
  (:method ((drawing-object line-end-object)) 0)
  (:method ((drawing-object image-object))
    (image-object-columns drawing-object)))

(defun run-type (string pos)
  "Return the char-type the character at POS of STRING starts a run with:
:emoji for an emoji, and for a character the emoji variation selector or a
keycap mark follows (❤️, 1️⃣), which asks for its emoji form; otherwise its
char-type."
  (let ((type (char-type (char string pos))))
    (if (and (not (member type '(:control :emoji)))
             (< (1+ pos) (length string))
             (member (char-code (char string (1+ pos))) '(#xFE0F #x20E3)))
        :emoji
        type)))

(defun emoji-run-end (string pos)
  "Return where the emoji run starting at POS of STRING ends: it takes the
emoji after it and the characters continuing their sequences (see
emoji-sequence-code-p), and the character each zero-width joiner joins, so
a sequence is drawn as one glyph."
  (loop :with end := (1+ pos)
        :while (< end (length string))
        :do (let ((code (char-code (char string end))))
              (cond ((= code #x200D)
                     (setf end (min (length string) (+ end 2))))
                    ((or (emoji-sequence-code-p code)
                         (eq :emoji (run-type string end)))
                     (incf end))
                    (t
                     (return end))))
        :finally (return end)))

(defun split-string-by-character-type (string)
  "Split STRING into runs of one char-type each, as (TYPE . SUBSTRING).
Control characters are runs of their own, and an emoji run keeps whole
emoji sequences (see emoji-run-end)."
  (loop :with pos := 0 :and items := '()
        :while (< pos (length string))
        :do (let* ((type (run-type string pos))
                   (end (if (eq type :emoji)
                            (emoji-run-end string pos)
                            (loop :with end := (1+ pos)
                                  :while (and (< end (length string))
                                              (not (eq type :control))
                                              (eq type (run-type string end)))
                                  :do (incf end)
                                  :finally (return end)))))
              (push (cons type (subseq string pos end)) items)
              (setf pos end))
        :finally (return (nreverse items))))

(defun make-line-end-object (string attribute type offset &optional source)
  (let ((attribute (and attribute (ensure-attribute attribute nil))))
    (make-instance 'line-end-object
                   :offset offset
                   :string string
                   :attribute attribute
                   :type type
                   :source source)))

(defun object-source-for-run (source start length pure-p)
  "Which part of SOURCE a run covers: the slice at string offset START with LENGTH. e.g.
offset 1, length 3 of pure text on (10 . 15) gives (11 . 14). tab expansions give the whole range,
since their inner columns are padding rather than buffer positions. sourceless runs give nil."
  (cond ((null source) nil)
        (pure-p (cons (+ (car source) start)
                      (+ (car source) start length)))
        (t source)))

;;; Split make-instance calls by class name so SBCL can cache each constructor
;;; independently (compile-time-known class name → inlined CTOR, bypassing
;;; the generic ENSURE-CACHED-CTOR lookup on every call).
(defun make-object-with-type (string attribute type &optional source)
  (let* ((attribute (and attribute (ensure-attribute attribute nil)))
         (within-cursor (and attribute (cursor-attribute-p attribute)))
         (resolved-string (case type
                            (:control (control-char (char string 0)))
                            (:zero-width
                             (make-string (length string) :initial-element #\·))
                            (otherwise string)))
         (resolved-attribute (case type
                               ((:control :zero-width)
                                (let ((attr (ensure-attribute 'special-char-attribute nil)))
                                  (if attribute
                                      (merge-attribute attribute attr)
                                      attr)))
                               (otherwise attribute))))
    (case type
      (:folder
       (make-instance 'folder-object
                      :string resolved-string :attribute resolved-attribute
                      :type type :within-cursor within-cursor :source source))
      (:icon
       (make-instance 'icon-object
                      :string resolved-string :attribute resolved-attribute
                      :type type :within-cursor within-cursor :source source))
      (:variable
       (make-instance 'variable-text-object
                      :string resolved-string :attribute resolved-attribute
                      :type type :within-cursor within-cursor :source source))
      (:emoji
       (make-instance 'emoji-object
                      :string resolved-string :attribute resolved-attribute
                      :type type :within-cursor within-cursor :source source))
      (:control
       (make-instance 'control-character-object
                      :string resolved-string :attribute resolved-attribute
                      :type type :within-cursor within-cursor :source source))
      (otherwise
       (make-instance 'text-object
                      :string resolved-string :attribute resolved-attribute
                      :type type :within-cursor within-cursor :source source)))))

(defun proportional-type (type proportional)
  "Return the char-type a text object of TYPE takes: :variable for the
monospace types when PROPORTIONAL (see proportional-text-p)."
  (if (and proportional (member type '(:latin :other)))
      :variable
      type))

(defun create-drawing-object (item &optional proportional)
  (cond ((and *line-wrap* (typep item 'logical-eol-cursor))
         (list (make-instance 'eol-cursor-object
                              :attribute (logical-eol-cursor-attribute item)
                              :color (parse-color
                                      (attribute-background
                                       (logical-eol-cursor-attribute item)))
                              :true-cursor-p (logical-eol-cursor-true-cursor-p item))))
        ((typep item 'logical-extend-to-eol)
         (list (make-instance 'extend-to-eol-object :color (logical-extend-to-eol-color item))))
        ((typep item 'logical-virtual-line-break)
         (list (make-instance 'virtual-line-break-object)))
        ((typep item 'logical-line-end)
         (let ((string (logical-line-end-string item))
               (attribute (logical-line-end-attribute item))
               (source (logical-item-source item))
               (pure (logical-item-pure-p item)))
           (loop :with pos := 0
                 :for (type . run) :in (split-string-by-character-type string)
                 :unless (alexandria:emptyp run)
                 :collect (let ((object (make-line-end-object
                                         run
                                         attribute
                                         type
                                         (logical-line-end-offset item)
                                         (object-source-for-run source pos (length run) pure))))
                            (incf pos (length run))
                            object))))
        (t
         (let ((string (item-string item))
               (attribute (item-attribute item))
               (source (and (typep item 'logical-item) (logical-item-source item))))
           (let ((pure (and source (logical-item-pure-p item))))
             (cond ((alexandria:emptyp string)
                    (list (make-instance 'void-object)))
                   ((and attribute (attribute-image attribute))
                    (list (make-instance 'image-object
                                         :image (attribute-image attribute)
                                         :width (attribute-width attribute)
                                         :height (attribute-height attribute)
                                         :attribute attribute
                                         :columns (string-width string)
                                         :source source)))
                   (t
                    (loop :with pos := 0
                          :for (type . run) :in (split-string-by-character-type string)
                          :unless (alexandria:emptyp run)
                          :collect (let ((object (make-object-with-type
                                                  run
                                                  attribute
                                                  (proportional-type type proportional)
                                                  (object-source-for-run
                                                   source
                                                   pos
                                                   (length run)
                                                   pure))))
                                     (incf pos (length run))
                                     object)))))))))

(defun create-drawing-objects (logical-line &optional proportional)
  (multiple-value-bind (items line-end-item)
      (compute-items-from-logical-line logical-line)
    (nconc (loop :for item :in items
                  :nconc (create-drawing-object item proportional))
           (when line-end-item
             (create-drawing-object line-end-item)))))

(defun make-letter-object (character attribute)
  (make-object-with-type (string character)
                         attribute
                         (char-type character)))

(defun separate-objects-by-width (objects view-width buffer)
  "Take one screen row's worth of OBJECTS, at most VIEW-WIDTH wide.
Returns (values ROW REST WHY): the row's objects, those left for the rows after it, and why the row
ended. :WRAPPED for running out of width, :VIRTUAL-LINE-BREAK for a newline inside virtual text, :END for
the end of the line. Only after :WRAPPED does the next row show more of the buffer's text, which is
what turning a row back into a buffer position needs to know."
  (flet ((explode-object (text-object)
           (check-type text-object text-object)
           (let* ((string (text-object-string text-object))
                  (source (drawing-object-source text-object))
                  ;; a string 'item' is pure when it maps 1:1 onto source. its important to
                  ;; distinguish this kind of strings because they're the ones that are used to
                  ;; resolve cursor click positions. it doesnt make much sense for string items
                  ;; that have a display string of a length that is different from the one
                  ;; that they originate from.
                  ;; e.g. consider the string 'hello' displayed as 'hey', we dont consider this
                  ;; a 'pure' string. because what should we do when the 'y' in 'hey' is clicked?
                  ;; where is the cursor supposed to be placed?
                  ;; so we just resolve the cursor properly for pure strings, for the case above,
                  ;; the cursor is just placed at the beginning of the impure string, on the
                  ;; letter 'h' in the word 'hello'.
                  (pure (and source (= (length string) (- (cdr source) (car source)))))
                  (char-type (text-object-type text-object))
                  (n (floor (length string) 2)))
             (loop :for (start part-string) :in (list (list 0 (subseq string 0 n))
                                                      (list n (subseq string n)))
                   :unless (alexandria:emptyp part-string)
                     :collect (make-object-with-type
                               part-string
                               (text-object-attribute text-object) char-type
                               (object-source-for-run source start (length part-string) pure))))))
    (let* ((wrap-line-character (variable-value 'wrap-line-character :default buffer))
           (wrap-line-attribute (variable-value 'wrap-line-attribute :default buffer))
           ;; Proportional text can end anywhere, so leave room for the wrap
           ;; character; monospace text always leaves exactly one cell.
           (limit (if (proportional-text-p buffer)
                      (- view-width
                         (object-width (make-letter-object wrap-line-character
                                                           wrap-line-attribute)))
                      (1- view-width))))
      (loop :with total-width := 0
            :and physical-line-objects := '()
            :for object := (pop objects)
            :while object
            :do (cond ((typep object 'virtual-line-break-object)
                       ;; a newline in virtual text, not a row that ran out of width, so no wrap
                       ;; marker and not :wrapped.
                       (return (values (nreverse physical-line-objects) objects :virtual-line-break)))
                      ((and (typep object 'image-object)
                            (< (- view-width total-width) (object-width object)))
                       ;; an image cannot be broken in half the way a text run is, so it moves whole
                       ;; to the next row. one that does not fit even a row of its own is cropped.
                       (if (null physical-line-objects)
                           (push (crop-image-object object (- view-width total-width))
                                 physical-line-objects)
                           (push object objects))
                       (return (values (nreverse physical-line-objects) objects :wrapped)))
                      ((and (typep object 'text-object)
                            (< limit (+ total-width (object-width object))))
                       (cond ((< 1 (length (text-object-string object)))
                              (setf objects (nconc (explode-object object) objects)))
                             (t
                              (push object objects)
                              (push (make-letter-object wrap-line-character
                                                        wrap-line-attribute)
                                    physical-line-objects)
                              (return (values (nreverse physical-line-objects)
                                              objects
                                              :wrapped)))))
                      (t
                       (incf total-width (object-width object))
                       (push object physical-line-objects)))
            :finally (return (values (nreverse physical-line-objects) nil :end))))))

(defun split-objects-at-virtual-line-breaks (objects)
  "Split OBJECTS into one list per screen row, consuming each `virtual-line-break-object'.
Returns a list of lists, never empty: a line with no breaks in it gives one row."
  (if (notany (lambda (object) (typep object 'virtual-line-break-object)) objects)
      (list objects)
      (let (rows row)
        (dolist (object objects)
          (if (typep object 'virtual-line-break-object)
              (progn (push (nreverse row) rows)
                     (setf row nil))
              (push object row)))
        (nreverse (cons (nreverse row) rows)))))

(defun render-row (view row)
  (lem-if:render-row (implementation) view row))

(defun reduce-list (list
                    &key (test (alexandria:required-argument :test))
                         (merge (alexandria:required-argument :merge)))
  ;; Destructive: operates on LIST in place.  Callers must pass freshly-
  ;; allocated lists (clip-objects-to-display-range and append both do).
  (let ((new '()))
    (loop :for current-list := list
          :for (current next rest) := current-list
          :do (cond ((alexandria:length= current-list 0)
                     (return))
                    ((alexandria:length= current-list 1)
                     (push current new)
                     (return))
                    ((funcall test current next)
                     (setf (car current-list)
                           (funcall merge current next))
                     (setf (cdr current-list)
                           (cddr current-list)))
                    (t
                     (push current new)
                     (pop list))))
    (nreverse new)))

(defun reduce-objects (objects)
  (reduce-list objects
               :test #'drawing-object-mergable-p
               :merge #'drawing-object-merge))

(defun drawing-objects-equal (objects1 objects2)
  "Compare two lists of drawing objects for equality.
Assumes inputs are already reduced (no adjacent mergeable objects)."
  (when (alexandria:length= objects1 objects2)
    (loop :for obj1 :in objects1
          :for obj2 :in objects2
          :always (drawing-object-equal obj1 obj2))))

(defun validate-cache-p (window y height objects)
  (loop :for (cache-y cache-height cache-objects) :in (drawing-cache window)
        :when (and (= y cache-y)
                   (= height cache-height)
                   (drawing-objects-equal objects cache-objects))
        :return t))

(defun remove-overlapped-cache-entries (entries y height)
  "Return ENTRIES without those of the rows that a line drawn at Y, HEIGHT
rows high, overlaps.  A taller line (larger text, an image) covers the rows
under it, which no longer show what their entries say: a later line equal
to one of them would not be drawn.  Pure, to be unit tested without a window."
  (remove-if (lambda (elt)
               (destructuring-bind (cache-y cache-height drawing-objects) elt
                 (declare (ignore drawing-objects))
                 (and (< cache-y (+ y height))
                      (< y (+ cache-y cache-height)))))
             entries))

(defun invalidate-cache (window y height)
  (setf (drawing-cache window)
        (remove-overlapped-cache-entries (drawing-cache window) y height)))

(defun remove-drawing-cache-entries-from (entries y)
  "Return ENTRIES with drawing-cache rows at or below Y removed.
Pure helper over the entry list so the eviction can be unit tested without
a window."
  (remove-if (lambda (elt)
               (>= (first elt) y))
             entries))

(defun invalidate-drawing-cache-from (window y)
  "Drop drawing-cache entries for screen rows at or below Y.
Counterpart to CLEAR-LINE-FINGERPRINT-CACHE-FROM for the drawing-object
cache: when the area from Y down is blanked by CLEAR-TO-END-OF-WINDOW
those rows no longer hold the objects their cache entries describe.  A
later frame whose restored content matches a stale entry (e.g. undoing a
large deletion) would otherwise pass VALIDATE-CACHE-P and skip the render,
leaving the row blank on persistent-texture frontends such as SDL2."
  (setf (drawing-cache window)
        (remove-drawing-cache-entries-from (drawing-cache window) y)))

(defun update-and-validate-cache-p (window y height objects)
  "Check cache validity for the already-reduced OBJECTS, storing them when they differ.
Returns T if the cached entry matches (render can be skipped)."
  (cond ((validate-cache-p window y height objects) t)
        (t
         (invalidate-cache window y height)
         (push (list y height objects)
               (drawing-cache window))
         nil)))

(defun render-row-with-caching (window y objects)
  "Lay OBJECTS out as one screen row of WINDOW at Y and draw it, unless it is already on screen.
Returns the laid-out row."
  (let* ((reduced (reduce-objects objects))
         (row (layout-row y reduced)))
    (unless (update-and-validate-cache-p window y (row-height row) reduced)
      (render-row (window-view window) row))
    row))

(defun text-row-metrics ()
  "The ascent and height of a row holding nothing but text, as (values ASCENT HEIGHT).
A frontend that does not report a baseline is taken to put it at the bottom of the row."
  (multiple-value-bind (cell-width cell-height cell-ascent)
      (lem-if:cell-pixel-size (implementation))
    (declare (ignore cell-width))
    (let ((height (or cell-height (lem-if:cell-height (implementation)))))
      (values (or cell-ascent height) height))))

(defun text-row-height ()
  (nth-value 1 (text-row-metrics)))

(defun row-metrics-of-objects (&rest object-lists)
  "The ascent and height a row of all the objects in OBJECT-LISTS needs, as (values ASCENT HEIGHT).
Everything shares one baseline, so the height is max ascent plus max descent, which can exceed any
single object's own height: an object with a tall ascent and short descent and one with a short
ascent and tall descent can each set one half of the row independently, so the row ends up taller
than either. An empty row is still one row of text tall.
The returned ASCENT is also the baseline's offset from the row's top, since the baseline sits
exactly ASCENT below it. `layout-row' uses it that way to hang everything on the row from it."
  (multiple-value-bind (ascent height) (text-row-metrics)
    (let ((descent (- height ascent)))
      (dolist (objects object-lists)
        (dolist (object objects)
          (let ((object-ascent (object-ascent object)))
            (setf ascent (max ascent object-ascent))
            (setf descent (max descent (- (object-height object) object-ascent))))))
      (values ascent (+ ascent descent)))))

(defun layout-row (top objects
                   &key
                     right-objects
                     (right-edge (and right-objects
                                      (alexandria:required-argument :right-edge))))
  "Lay OBJECTS out as one screen row with its top edge at TOP, as a `row'.
RIGHT-OBJECTS are laid out leftwards from RIGHT-EDGE instead, for a row drawn from both ends (the
modeline), so the left- and right-aligned objects share one baseline. Everything, including an
image, is positioned by its own ascent measured from that one shared baseline (see
`image-object-ascent'), so it stays correctly placed relative to the text beside it however tall
the row is.
An `extend-to-eol-object' is not placed. It draws nothing of its own and colors the row's full
height, so it becomes ROW-FILL-X and ROW-FILL-COLOR."
  (multiple-value-bind (ascent height) (row-metrics-of-objects objects right-objects)
    (let ((baseline (+ top ascent))
          (placements)
          (fill-x)
          (fill-color))
      (flet ((place (object x)
               (if (typep object 'extend-to-eol-object)
                   ;; only the first can show, it colors everything from its x rightwards.
                   (unless fill-color
                     (setf fill-x x
                           fill-color (extend-to-eol-object-color object)))
                   (push (make-placement object x (- baseline (object-ascent object)))
                         placements))))
        (loop :with x := 0
              :for object :in objects
              :do (place object x)
                  (incf x (object-width object)))
        (loop :with x := right-edge
              :for object :in right-objects
              :do (decf x (object-width object))
                  (place object x)))
      (make-row :top top
                :height height
                :baseline baseline
                :objects objects
                :right-objects right-objects
                :placements (nreverse placements)
                :fill-x fill-x
                :fill-color fill-color))))

(defun translate-row (row dy)
  "A copy of ROW moved DY down the view.
For a frontend that draws a row elsewhere than where it was laid out, a modeline drawn into the
bottom of the window's view rather than onto a surface of its own."
  (let ((moved (copy-row row)))
    (setf (row-top moved) (+ (row-top row) dy)
          (row-baseline moved) (+ (row-baseline row) dy)
          (row-placements moved)
          (loop :for placement :in (row-placements row)
                :collect (make-placement (placement-object placement)
                                         (placement-x placement)
                                         (+ (placement-top placement) dy))))
    moved))

;;; Line fingerprint cache — avoids creating drawing objects for unchanged lines

(defun line-fingerprint-cache (window)
  "Return WINDOW's line-fingerprint hash table, lazily allocating one.
Stored on the window's parameter plist so the cache lives and dies with
the window itself (no global state)."
  (or (window-parameter window 'line-fingerprint-cache)
      (setf (window-parameter window 'line-fingerprint-cache)
            (make-hash-table :test 'eql))))

(defun clear-line-fingerprint-cache (window)
  "Drop all cached line fingerprints on WINDOW.  Invoked when the screen
is force-redrawn or marked as needing redraw, since cached heights may
no longer reflect the current layout."
  (alexandria:when-let ((cache (window-parameter window 'line-fingerprint-cache)))
    (clrhash cache)))

(defun evict-line-fingerprints-from (cache y)
  "Remove fingerprint entries in CACHE for screen rows at or below Y.
Pure helper over the hash table so it can be unit tested without a window."
  (loop :for key :being :the :hash-keys :of cache
        :when (>= key y)
        :collect key :into stale
        :finally (dolist (key stale)
                   (remhash key cache))))

(defun clear-line-fingerprint-cache-from (window y)
  "Drop cached line fingerprints for screen rows at or below Y on WINDOW.
Called when the area from Y down is about to be blanked by
CLEAR-TO-END-OF-WINDOW: those rows no longer hold the content their cached
fingerprints describe.  Leaving them would let a later frame whose restored
content happens to match a stale fingerprint (e.g. undoing a large
deletion) skip the render, leaving the row blank on persistent-texture
frontends such as SDL2."
  (alexandria:when-let ((cache (window-parameter window 'line-fingerprint-cache)))
    (evict-line-fingerprints-from cache y)))

(defun item-content-hash (item)
  "Return a content-based hash for ITEM.

SXHASH on STANDARD-OBJECTs and STRUCTURE-OBJECTs is identity-based in
SBCL, so an attribute mutated in place (e.g. recoloring the shared CURSOR
attribute via SET-ATTRIBUTE) keeps the same SXHASH even though its visible
content changed.  Hashing attribute/color content keeps the line
fingerprint consistent with ATTRIBUTE-EQUAL and avoids stale glyphs
(ghosting) when an attribute is mutated rather than replaced."
  (typecase item
    (attribute
     (let ((hash 5381))
       (declare (type fixnum hash))
       (flet ((mix (x)
                (setf hash (logand most-positive-fixnum
                                   (+ (* hash 33) (item-content-hash x))))))
         (mix (attribute-foreground item))
         (mix (attribute-background item))
         (mix (attribute-reverse item))
         (mix (attribute-bold item))
         (mix (attribute-underline item))
         (mix (attribute-underline-style item))
         (mix (attribute-italic item))
         (mix (attribute-strikethrough item))
         (mix (attribute-dim item))
         (mix (attribute-link item)))
       hash))
    (lem/common/color:color
     (logand most-positive-fixnum
             (+ (* 33 (+ (* 33 (lem/common/color:color-red item))
                         (lem/common/color:color-green item)))
                (lem/common/color:color-blue item))))
    (cons
     ;; Descend so attributes nested inside sublists (the (start end
     ;; attribute) entries of LOGICAL-LINE-ATTRIBUTES) are content-hashed
     ;; rather than caught by the identity-based SXHASH of the sublist.
     (let ((hash 5381))
       (declare (type fixnum hash))
       (loop :for x := item :then (cdr x)
             :while (consp x)
             :do (setf hash (logand most-positive-fixnum
                                    (+ (* hash 33) (item-content-hash (car x)))))
             :finally (when x
                        (setf hash (logand most-positive-fixnum
                                           (+ (* hash 33) (item-content-hash x))))))
       hash))
    (logical-item
     (let ((hash (sxhash (type-of item))))
       (declare (type fixnum hash))
       (flet ((mix (x)
                (setf hash (logand most-positive-fixnum
                                   (+ (* hash 33) (item-content-hash x))))))
         (mix (logical-item-source item))
         (when (typep item 'logical-string)
           (mix (logical-string-string item))
           (mix (logical-string-attribute item)))
         (when (typep item 'logical-line-end)
           (mix (logical-line-end-offset item)))
         (when (typep item 'logical-eol-cursor)
           (mix (logical-eol-cursor-attribute item)))
         (when (typep item 'logical-extend-to-eol)
           (mix (logical-extend-to-eol-color item))))
       hash))
    (t (sxhash item))))

(defun djb2 (hash item)
  "Hash with seed and item using djb2 hash algorithm"
  (declare (type fixnum hash))
  (logand most-positive-fixnum
          (+ (* hash 33)
             (item-content-hash item))))

(defun mix-hashes (&rest items)
  "Fold ITEMS into one fixnum hash, descending into nested lists. Iterative
over the top-level spine and tolerant of improper (dotted) lists."
  (declare (dynamic-extent items))
  (let ((hash 5381))
    (labels ((mix-list (x)
               (loop :while (consp x)
                     :do (setf hash (djb2 hash (car x)))
                         (setf x (cdr x)))
               (when x
                 (setf hash (djb2 hash x)))))
      (dolist (item items)
        (if (consp item)
            (mix-list item)
            (setf hash (djb2 hash item))))
      hash)))

(defun compute-line-fingerprint (logical-line scroll-start left-side-width)
  "Compute a cheap fingerprint for a logical line's display state."
  (mix-hashes
   (logical-line-items logical-line)
   (logical-line-end-of-line-cursor-attribute logical-line)
   (logical-line-extend-to-end logical-line)
   (logical-line-line-end-overlay logical-line)
   scroll-start
   left-side-width))

(defun screen-row-height (screen-row)
  (row-height (screen-row-row screen-row)))

(defun window-screen-rows (window)
  "Every screen row of WINDOW, top to bottom, as recorded while it was drawn."
  (window-parameter window 'screen-rows))

(defun (setf window-screen-rows) (rows window)
  (setf (window-parameter window 'screen-rows) rows))

(defun window-screen-row-index-at-y (window y)
  "Index of the screen row Y falls in, counted from the top of WINDOW's view, or NIL when Y is past
the last row drawn or the window has not been drawn yet. Y is in the frontend's units.
Walks the rows because they are not all one height, so there is nothing to divide by."
  (loop :with top := 0
        :for row :in (window-screen-rows window)
        :for index :from 0
        :do (when (< y (+ top (screen-row-height row)))
              (return index))
            (incf top (screen-row-height row))))

(defun window-screen-row-at-index (window index)
  "WINDOW's screen row at INDEX, counted from the top of its view, or NIL if no row was drawn
there."
  (nth index (window-screen-rows window)))

(defun screen-row-column-at-x (screen-row x)
  "The column of SCREEN-ROW's line that pixel X, measured from the window's left edge, is over.
Walks the objects drawn rather than dividing by a cell width, which would miscount every row holding
something not one cell wide."
  (let ((column 0)
        (right (screen-row-left-width screen-row)))
    (dolist (placement (row-placements (screen-row-row screen-row)))
      (let ((object (placement-object placement))
            (left (placement-x placement)))
        ;; skip the left area: line numbers and the like, which account for no column
        (when (<= (screen-row-left-width screen-row) left)
          (let ((width (object-width object)))
            (when (and (plusp width) (< x (+ left width)))
              (return-from screen-row-column-at-x
                (+ column (floor (* (object-columns object) (- x left)) width))))
            (incf column (object-columns object))
            (setf right (max right (+ left width)))))))
    ;; no object under x, so it is out past the line where the window is plain cells. callers clamp
    ;; this to the line's end.
    (+ column (floor (max 0 (- x right)) (lem-if:cell-width (implementation))))))

(defun drawing-object-source-at-column (object subcol)
  "Which buffer offset appears at cell SUBCOL of OBJECT. e.g. cell 2 of text showing buffer
10-15 gives 12, and either half of a wide character gives its offset. tab expansions and images
give their start, virtual text gives nil."
  (let ((source (drawing-object-source object)))
    (cond ((null source)
           nil)
          ((not (typep object 'text-object))
           (car source))
          (t (let ((string (text-object-string object)))
               (if (= (length string) (- (cdr source) (car source)))
                   (loop :with w := 0 :and i := 0
                         :for c :across string
                         :for cw := (string-width (string c))
                         :while (<= (+ w cw) subcol)
                         :do (incf w cw)
                             (incf i)
                         :finally (return (+ (car source) i)))
                   (car source)))))))

(defun screen-row-source-at-column (screen-row column)
  "Which buffer offset is displayed at column COLUMN of SCREEN-ROW. reads the drawn objects
left to right instead of the buffer, so folds, tabs, and virtual text give exact positions.
clicks on virtual text give the end of the preceding real text. gives NIL for clicks past the
line's end, or on leading virtual text with nothing real before it."
  (let ((col 0)
        (source))
    (dolist (placement (row-placements (screen-row-row screen-row)))
      (let ((object (placement-object placement)))
        (when (<= (screen-row-left-width screen-row) (placement-x placement))
          (let ((w (object-columns object)))
            (when (< column (+ col w))
              (return-from screen-row-source-at-column
                (or (drawing-object-source-at-column object (- column col))
                    source)))
            (incf col w)
            (alexandria:when-let ((s (drawing-object-source object)))
              (setf source (cdr s)))))))))

(defun move-point-to-joined-offset (point line-number offset)
  "Move POINT to OFFSET, counted in buffer characters from the start of LINE-NUMBER's line
and continuing onto following lines, each newline counting as one. returns T, or NIL when
the line is gone."
  (when (move-to-line point line-number)
    (loop :for len := (length (line-string point))
          :while (> offset len)
          :do (decf offset (1+ len))
              (unless (line-offset point 1)
                (line-end point)
                (return-from move-point-to-joined-offset t)))
    (line-offset point 0 (min offset (length (line-string point))))
    t))

(defun move-point-to-row-source (point window column row-index)
  "Move POINT to the buffer position displayed at column COLUMN of WINDOW's screen row ROW-INDEX.
returns T on success, NIL when the row wasn't drawn or the column shows no buffer text."
  (alexandria:when-let ((row (window-screen-row-at-index window row-index)))
    (alexandria:when-let ((offset (screen-row-source-at-column row column)))
      (move-point-to-joined-offset point (screen-row-line-number row) offset))))

(defun check-line-fingerprint (window y fingerprint)
  "Check if the fingerprint for line at Y matches. Returns the cached list of rows, or NIL.
One entry per row, so a line taken from the cache still contributes its rows to
`window-screen-rows'."
  (let ((cache (line-fingerprint-cache window)))
    (multiple-value-bind (entry found) (gethash y cache)
      (when (and found (eql (car entry) fingerprint))
        (cdr entry)))))

(defun evict-line-fingerprint-shadow (cache y height)
  "Remove entries in CACHE for the rows a HEIGHT-tall line at Y covers.
Loops over the cache's keys, not over every Y in the range: on a pixel frontend that range is one
iteration per pixel, against a cache holding one entry per line drawn."
  (let ((end (+ y height))
        (stale))
    (loop :for row :being :the :hash-keys :of cache
          :when (and (< y row) (< row end))
          :do (push row stale))
    (dolist (row stale)
      (remhash row cache))))

(defun update-line-fingerprint (window y fingerprint rows)
  "Store the fingerprint and ROWS for line at Y, and drop the rows it covers.
ROWS is one `screen-row' per screen row the line drew, as the redraw functions collect them."
  (let ((cache (line-fingerprint-cache window)))
    (setf (gethash y cache) (cons fingerprint rows))
    (evict-line-fingerprint-shadow cache
                                   y
                                   (reduce #'+ rows :key #'screen-row-height :initial-value 0))))

(defun left-side-character-count (left-side-objects)
  (loop :for obj :in left-side-objects
        :when (typep obj 'text-object)
        :sum (length (text-object-string obj))))

(defun wrapped-left-side-objects (left-side-objects left-side-width)
  "left-side objects for a wrapped line's continuation rows, replacing the LEFT-SIDE-OBJECTS that
are shown on its first row, supplied by the active modes via `compute-wrap-left-area-content`
to fill LEFT-SIDE-WIDTH and preserve alignment."
  (copy-list (compute-wrap-left-area-content
              *active-modes*
              left-side-width
              (left-side-character-count left-side-objects))))

(defun map-wrapped-rows (window logical-line left-side-objects left-side-width function)
  "Split LOGICAL-LINE into the rows line wrapping draws it as, calling FUNCTION with each row's left
side objects, its objects and a keyword whose value indicates the reason it ended (see
`separate-objects-by-width'), top to bottom until FUNCTION returns NIL."
  (let ((objects (create-drawing-objects logical-line (proportional-text-p (window-buffer window))))
        (width (- (window-view-width window) left-side-width))
        (side left-side-objects))
    (loop :for first := t :then nil
          ;; an empty row is still a row when more of the line follows, which is what a break at
          ;; the very start of the virtual text asks for. an empty line is also one row.
          :while (or first objects)
          :do (multiple-value-bind (row rest why)
                  (separate-objects-by-width objects width (window-buffer window))
                (unless (funcall function side row why)
                  (return))
                ;; only the first row carries the real left area, the rest get the wrap padding.
                (when (and first rest)
                  (setf side (wrapped-left-side-objects left-side-objects left-side-width)))
                (setf objects rest)))))

(defun redraw-logical-line-when-line-wrapping (window
                                               y
                                               logical-line
                                               left-side-objects
                                               left-side-width)
  (let ((rows)
        (wrap-index 0))
    (map-wrapped-rows window
                      logical-line
                      left-side-objects
                      left-side-width
                      (lambda (side objects why)
                        (let ((row (render-row-with-caching window y (append side objects))))
                          (incf y (row-height row))
                          (push (make-screen-row :row row
                                                 :wrap-index wrap-index
                                                 :left-width left-side-width)
                                rows)
                          ;; only running out of width advances the position, a virtual-text break
                          ;; does not.
                          (when (eq why :wrapped)
                            (incf wrap-index))
                          (< y (window-view-height window)))))
    (nreverse rows)))

(defun find-cursor-object (objects)
  (loop :for object :in objects
        :and x := 0 :then (+ x (object-width object))
        :when (cursor-object-p object)
        :return (values object x)))

(defun horizontal-scroll-start (window)
  (or (window-parameter window 'horizontal-scroll-start)
      0))

(defun (setf horizontal-scroll-start) (x window)
  (setf (window-parameter window 'horizontal-scroll-start) x))

(defun extract-object-in-display-range (objects start-x end-x)
  (loop :for object :in objects
        :and x := 0 :then (+ x (object-width object))
        :when (and (<= start-x x)
                   (<= (+ x (object-width object)) end-x))
        :collect object))

(defun clip-objects-to-display-range (objects start-x end-x)
  "Extract and clip objects to [start-x, end-x). Only explodes text-objects
that straddle a boundary; fully-visible objects pass through unchanged.
For straddling text-objects, computes per-character width from the object's
total width / length (exact for monospace fonts) to find the visible substring,
creating zero temporary letter-objects."
  (let ((result '())
        (x 0))
    (dolist (object objects)
      (let* ((w (object-width object))
             (obj-end (+ x w)))
        (cond
          ;; Fully before visible range - skip
          ((<= obj-end start-x) nil)
          ;; Fully after visible range - done
          ((<= end-x x) (return))
          ;; Fully within visible range - include as-is (no allocation)
          ((and (<= start-x x) (<= obj-end end-x))
           (push object result))
          ;; Straddles boundary and is a text-object - extract visible substring
          ;; Uses total-width/length to compute per-char width (exact for monospace,
          ;; the font type Lem uses). No letter-object creation needed.
          ((typep object 'text-object)
           (let* ((string (text-object-string object))
                  (len (length string))
                  (per-char-width (if (> len 0) (/ w len) 0))
                  (char-x x)
                  (start-idx nil)
                  (end-idx 0))
             (loop :for i :from 0 :below len
                   :do (cond
                         ((>= char-x end-x) (return))
                         ((and (<= start-x char-x)
                               (<= (+ char-x per-char-width) end-x))
                          (when (null start-idx) (setf start-idx i))
                          (setf end-idx (1+ i))))
                       (incf char-x per-char-width))
             ;; Create one text-object for the visible substring
             (when start-idx
               (let ((source (drawing-object-source object)))
                 (push (make-object-with-type
                        (subseq string start-idx end-idx)
                        (text-object-attribute object)
                        (text-object-type object)
                        (object-source-for-run source
                                               start-idx
                                               (- end-idx start-idx)
                                               (and source
                                                    (= len (- (cdr source) (car source))))))
                       result)))))
          ;; an image crossing the right edge is cut down to what fits. the left edge is not, since
          ;; that needs an offset into the image and an image-object carries only a visible width.
          ((and (typep object 'image-object) (< x end-x) (< end-x obj-end))
           (push (crop-image-object object (- end-x x)) result))
          ;; Non-text objects straddling boundary - include
          (t (push object result)))
        (incf x w)))
    (nreverse result)))

(defun redraw-logical-line-when-horizontal-scroll (window
                                                   y
                                                   logical-line
                                                   left-side-objects
                                                   left-side-width)
  (let* ((scroll-before (horizontal-scroll-start window))
         (fingerprint (compute-line-fingerprint logical-line
                                                scroll-before
                                                left-side-width)))
    ;; Early exit if line content unchanged
    (alexandria:when-let ((cached-rows (check-line-fingerprint window y fingerprint)))
      (return-from redraw-logical-line-when-horizontal-scroll cached-rows))
    (let* ((rows (split-objects-at-virtual-line-breaks (create-drawing-objects logical-line (proportional-text-p (window-buffer window)))))
           (screen-rows)
           (total-height 0))
      ;; the cursor is on one of the rows, scrolling follows it there.
      (dolist (row-objects rows)
        (multiple-value-bind (cursor-object cursor-x)
            (find-cursor-object row-objects)
          (when cursor-object
            (let ((width (- (window-view-width window) left-side-width)))
              (cond ((< cursor-x (horizontal-scroll-start window))
                     (setf (horizontal-scroll-start window) cursor-x))
                    ((< (+ (horizontal-scroll-start window)
                           width)
                        (+ cursor-x (object-width cursor-object)))
                     (setf (horizontal-scroll-start window)
                           (+ (- cursor-x width)
                              (object-width cursor-object)))))))))
      (let ((wrapped-left-side-objects
              (when (rest rows)
                (wrapped-left-side-objects left-side-objects left-side-width))))
        (loop :for row-objects :in rows
              ;; only the first row carries the real left area, the rest get the wrap padding.
              :for side := left-side-objects :then wrapped-left-side-objects
              :do (let* ((clipped (clip-objects-to-display-range
                                   row-objects
                                   (horizontal-scroll-start window)
                                   (+ (horizontal-scroll-start window)
                                      (window-view-width window))))
                         (row (render-row-with-caching window (+ y total-height)
                                                       (append side clipped))))
                    (incf total-height (row-height row))
                    ;; wrapping is off here, so every row begins where the line does, index 0
                    (push (make-screen-row :row row :wrap-index 0 :left-width left-side-width)
                          screen-rows))
                  ;; y is in the frontend's units, as is the bound
                  (when (<= (window-view-height window) (+ y total-height))
                    (return))))
      (setf screen-rows (nreverse screen-rows))
      ;; Reuse fingerprint if scroll position didn't change; avoids redundant sxhash
      (update-line-fingerprint
       window y
       (if (eql scroll-before (horizontal-scroll-start window))
           fingerprint
           (compute-line-fingerprint logical-line
                                     (horizontal-scroll-start window)
                                     left-side-width))
       screen-rows)
      screen-rows)))

(defun logical-line-left-side-objects (logical-line)
  (alexandria:when-let (content (logical-line-left-content logical-line))
    (mapcan #'create-drawing-object
            (items-from-string-and-attributes
             (lem/buffer/line:content-string content)
             (lem/buffer/line:content-attributes content)))))

(defun row-start-and-height (objects &optional side-objects)
  (let ((starts (loop :for object :in objects
                      :for source := (drawing-object-source object)
                      :when source :collect (car source))))
    (cons (and starts (reduce #'min starts))
          (nth-value 1 (row-metrics-of-objects side-objects objects)))))

(defun logical-line-rows (window logical-line)
  "The rows `redraw-lines' draws LOGICAL-LINE as in WINDOW, each as (START . HEIGHT).
START is the source offset the row's buffer text starts at, NIL for a row of only virtual text, and
the HEIGHT is the row's height. stops past the view's height."
  (let* ((left-side-objects (logical-line-left-side-objects logical-line))
         (left-side-width (reduce #'+ left-side-objects :key #'object-width)))
    (if *line-wrap*
        (let ((total 0)
              (rows))
          (map-wrapped-rows window
                            logical-line
                            left-side-objects
                            left-side-width
                            (lambda (side objects why)
                              (declare (ignore why))
                              (let ((row (row-start-and-height objects side)))
                                (push row rows)
                                (incf total (cdr row))
                                (<= total (window-view-height window)))))
          (nreverse rows))
        (let* ((rows (split-objects-at-virtual-line-breaks (create-drawing-objects logical-line (proportional-text-p (window-buffer window)))))
               (wrapped (when (rest rows)
                          (wrapped-left-side-objects left-side-objects left-side-width))))
          (loop :for row :in rows
                :for side := left-side-objects :then wrapped
                :collect (row-start-and-height row side))))))

(defun visual-line-rows (window point)
  "The rows of POINT's visual line in WINDOW, see `logical-line-rows'."
  (with-point ((start point))
    (let* ((*active-modes* (get-active-modes-class-instance (window-buffer window)))
           (*line-wrap* (variable-value 'line-wrap :default (window-buffer window)))
           (logical-line (create-logical-line (visual-line-beginning start)
                                              (get-window-overlays window)
                                              *active-modes*)))
      (and logical-line (logical-line-rows window logical-line)))))

(defun redraw-lines (window)
  (let* ((*line-wrap* (variable-value 'line-wrap
                                      :default (window-buffer window)))
         (redraw-fn (if *line-wrap*
                        #'redraw-logical-line-when-line-wrapping
                        #'redraw-logical-line-when-horizontal-scroll)))
    (let ((y 0)
          (height (window-view-height window))
          ;; every row drawn, in reverse. see `window-screen-rows'
          (rows)
          left-side-width)
      (block outer
        (do-logical-line (logical-line window line-point)
          (let* ((left-side-objects (logical-line-left-side-objects logical-line)))
            (setf left-side-width
                  (loop :for object :in left-side-objects
                        :sum (object-width object)))
            (let ((line-rows
                    (funcall redraw-fn window y logical-line left-side-objects left-side-width))
                  ;; read once, shared by the line's rows
                  (line-number (line-number-at-point line-point)))
              (loop :for row :in line-rows
                    :do (setf (screen-row-line-number row) line-number)
                        (push row rows)
                        (incf y (screen-row-height row))))
            (unless (< y height)
              (return-from outer)))))
      (setf (window-screen-rows window) (nreverse rows))
      (when (< y height)
        (clear-line-fingerprint-cache-from window y)
        (invalidate-drawing-cache-from window y)
        (lem-if:clear-to-end-of-window (implementation) (window-view window) y))
      (setf (window-left-width window)
            (floor left-side-width (lem-if:cell-width (implementation)))))))

(defun call-with-display-error (function)
  (handler-bind ((error (lambda (e)
                          (log:error "~A"
                                     (with-output-to-string (out)
                                       (format out "~A~%" e)
                                       (uiop:print-backtrace :stream out :condition e)))
                          (message "~A" e)
                          (return-from call-with-display-error))))
    (funcall function)))

(defmacro with-display-error (() &body body)
  `(call-with-display-error (lambda () ,@body)))

(defun make-modeline-objects (window default-attribute)
  (let ((left-objects '())
        (right-objects '()))
    (modeline-apply window
                    (lambda (string attribute alignment)
                      (case alignment
                        ((:right)
                         (alexandria:nconcf
                          right-objects
                           (create-drawing-object
                            (make-logical-string :string string
                                                 :attribute attribute
                                                 :source nil))))
                        (otherwise
                         (alexandria:nconcf left-objects
                                             (create-drawing-object
                                              (make-logical-string :string string
                                                                   :attribute attribute
                                                                   :source nil))))))
                    default-attribute)
    (values left-objects
            right-objects)))

(defun redraw-modeline (window force)
  (declare (ignore force))
  ;; TODO: cache
  (when (window-use-modeline-p window)
    (let* ((view (window-view window))
           (default-attribute (ensure-attribute
                               (if (eq window (current-window))
                                   'modeline
                                   'modeline-inactive))))
      (multiple-value-bind (left-objects right-objects)
          (make-modeline-objects window default-attribute)
        ;; top 0: only the frontend knows where the modeline actually goes on screen. see
        ;; `lem-if:render-modeline-row'.
        (lem-if:render-modeline-row (implementation)
                                    view
                                    (layout-row 0
                                                left-objects
                                                :right-objects right-objects
                                                :right-edge (lem-if:view-width (implementation)
                                                                               view))
                                    default-attribute)))))

(defun get-background-color-of-window (window)
  (cond ((typep window 'floating-window)
         (or (floating-window-background-color window)
             (lem-if:floating-window-background-color (implementation) window)))
        ((eq window (current-window))
         nil)
        ((eq window (window-parent (current-window)))
         nil)
        ((and (inactive-window-background-color)
              (eq 'window (type-of window)))
         (inactive-window-background-color))
        (t nil)))

(defmethod redraw-buffer :around (implementation buffer window force)
  (with-display-error ()
    (lem-if:redraw-view-before (implementation)
                               (window-view window))
    (let ((lem-if:*background-color-of-drawing-window*
            (get-background-color-of-window window)))
      (call-next-method))
    (when (window-use-modeline-p window)
      (redraw-modeline window
                       (or (window-need-to-redraw-p window)
                           force)))
    (lem-if:redraw-view-after (implementation)
                              (window-view window))))

(defun clear-cache-if-screen-modified (window force)
  (when (or force (window-need-to-redraw-p window))
    (setf (drawing-cache window) '())
    (clear-line-fingerprint-cache window)))

(defmethod redraw-buffer (implementation (buffer text-buffer) window force)
  (assert (eq buffer (window-buffer window)))
  (clear-cache-if-screen-modified window force)
  (let ((*literal-private-use* (buffer-value buffer :literal-private-use)))
    (redraw-lines window))
  (finish-redraw window))
