(defpackage :lem-stele/screen
  (:use :cl)
  (:local-nicknames (:native :clairn/native-element)
                    (:platform :clairn/platform)
                    (:keyboard :lem-stele/keyboard)
                    (:view :lem-stele/view))
  (:export :screen
           :make-screen
           :screen-columns
           :screen-rows
           :screen-font-family
           :screen-font-size
           :screen-component
           :frame
           :make-frame
           :snapshot
           :make-snapshot
           :publish-frame
           :post-to-screen
           :call-on-screen
           :char-advance
           :cell-size
           :change-font
           :prompt-for-color
           :js-eval
           :resize-screen))
(in-package :lem-stele/screen)

;;; The page of the Stele application shows Lem's display with a widget for
;;; each of Lem's windows: an element of its own, placed where the window
;;; is, which is a native element of Clairn (docs/gui-engine.md 5.6 in
;;; Clairn) that paints the window (NATIVE-PAINT) and gets the window
;;; system's events over it (NATIVE-EVENT).  The bar of a window's modeline
;;; is a widget of its own, above the windows, which the page shadows.  Below them, the background is
;;; a native element as large as the page: it paints the display's
;;; background, measures the display, and takes the keys when no widget has
;;; them.
;;;
;;; Two threads: the window's (Clairn's event loop, the main thread) paints
;;; and takes the events; Lem's editor thread draws the views and publishes
;;; a FRAME at each lem-if:update-display.  A frame is not changed after it
;;; is published, so the window's thread reads it without a lock.  The
;;; editor thread has the window's thread take the frame (APPLY-FRAME) by
;;; posting a function to Clairn's loop (POST-TO-SCREEN).  Taking a frame
;;; sets the LAYOUT, Stele's state of which widgets there are and where,
;;; whose component puts their elements on the page; a widget whose window
;;; shows something else is painted again, the others keep their picture.

(defparameter *default-font-size* 15)

(defparameter *default-line-spacing* 1.1
  "The height of a row, in heights of the font's line.")

(defparameter *margin* '(10 . 6)
  "The px between the display's cells and the window's edges: (left-and-right . top-and-bottom).")

(defparameter *corner-radius* 7
  "The px of the rounded corners of floating windows.")

(defparameter *modeline-radius* 4
  "The px of the rounded corners of a modeline's bar.")

(defparameter *modeline-lights*
  '((:current . 0.16)
    (:other . 0.08))
  "The share of the foreground in the line of light along the top of the
modeline's bar, for the current window and for the others.  The bar is an
element of its own, which the page shadows (*css* of stele.lisp): with the
light along its top, it looks raised over the windows.")

(defparameter *tab-inset* 5
  "The px between the top of the header's row and the top of its tabs.")

(defparameter *tab-radius* 6
  "The px of the rounded top corners of a tab.")

(defparameter *tab-accent-height* 2
  "The px of the line in the active tab's color along the active tab's top.")

(defparameter *tab-shares*
  '(:other-fill 0.07 :other-text 0.55 :rule 0.14)
  "The shares of the foreground, over the tab bar's color, in the fill of
the tabs not active, their text, and the line along the bottom of the bar.")

(defparameter *resize-wait* 0.05
  "The seconds that the window's thread waits, when the window is resized,
for the editor to lay the display out again, before it draws.")

(defparameter *wheel-pixels-per-line* 100
  "The px of a wheel event (Clairn gives 100 for each notch) that scroll a line.")

(defparameter *icon-font-directory*
  (asdf:system-relative-pathname "lem-stele" "../sdl3/resources/fonts/")
  "The icon fonts that Lem's icons (see lem:icon-value) are drawn with: those
of the SDL3 frontend, whose table of icons (icon.lisp) this frontend loads.")

(defparameter *icon-fonts*
  '("fontawesome.ttf" "file-icons.ttf" "material-design-icons.ttf" "octicons.ttf")
  "The files of the icon fonts, in *ICON-FONT-DIRECTORY*: each is the font
of the family of its name.")

(defvar *icon-fonts-registered* nil
  "True once the icon fonts are given to Clairn, which keeps them.")

(defstruct snapshot
  "A view as a frame shows it: ID (the view), its kind, position and size
in cells, rows (a vector of lists of runs), the rows each row takes
\(HEIGHTS, a vector: a row more than one high covers the rows under it) and
modeline (a list of runs, or NIL).  HTML is the page that the window shows
over its rows (its buffer is an HTML buffer), or NIL."
  id kind x y width height use-modeline border border-shape lines (heights nil) modeline
  (html nil))

(defstruct frame
  "What the screen shows: SNAPSHOTS from the bottom up, the display's
FOREGROUND and BACKGROUND (lem:colors), CURSOR (column . row) on the display
or NIL, CURRENT, the ID of the snapshot of the current window, the
CURSOR-TYPE, SEPARATOR, the (foreground . background) of the line between
side-by-side windows, BORDER, the color of the borders of floating windows,
and TABS, the backgrounds (active . other) that frame-multiplexer gives its
tabs in the header window."
  (snapshots '())
  foreground
  background
  (cursor nil)
  (current nil)
  (cursor-type :box)
  separator
  border
  (tabs nil))

(stele/ui:defmodel layout ()
  ((entries :initform '() :accessor layout-entries
            :documentation "(id left top width height) of each widget in px, from
the bottom up."))
  (:documentation "Which widgets the page has and where: Stele's state, which
the component of the screen shows."))

(defclass screen ()
  ((element :initform nil :accessor screen-element
            :documentation "The background's element.")
   (backend :initform nil :accessor screen-backend
            :documentation "Stele's backend of the page, for calls made outside its events.")
   (start-function :initarg :start-function :accessor screen-start-function
                   :documentation "Called once with no arguments when the screen first
knows its size: starts the editor thread.")
   (input-function :initarg :input-function :initform nil :reader screen-input-function
                   :documentation "Called with no arguments on the window's thread
before each input (a key, text, a press of a mouse button, the wheel) is
given to the editor, or NIL.")
   (font-family :initarg :font-family :initform nil :accessor screen-font-family
                :documentation "The family of the display's font, or NIL for the
system's monospace.")
   (font-size :initarg :font-size :initform *default-font-size* :accessor screen-font-size
              :documentation "The size of the fonts, in px.")
   (variable-font-family :initarg :variable-font-family :initform nil
                         :accessor screen-variable-font-family
                         :documentation "The family of the proportional font, or NIL for the
system's sans-serif.")
   (advances :initform (make-hash-table) :accessor screen-advances
             :documentation "The advance of each character measured in the proportional
font, in cells, by the editor thread (see CHAR-ADVANCE).  A new table when
the fonts change.")
   (fonts :initform nil :accessor screen-fonts
          :documentation "(regular . bold), opened on the window's thread.")
   (other-fonts :initform (make-hash-table :test 'equal) :reader screen-other-fonts
                :documentation "The fonts of runs that are not in the display's
\(see view:run-font), by their names, opened at the display's size.")
   (cell-width :initform 1 :accessor screen-cell-width)
   (cell-height :initform 1 :accessor screen-cell-height)
   (line-spacing :initarg :line-spacing :initform *default-line-spacing*
                 :accessor screen-line-spacing)
   (baseline :initform 0 :accessor screen-baseline
             :documentation "The px from the top of a cell to the baseline of its text.")
   (columns :initform 80 :accessor screen-columns
            :documentation "The display's width in cells.")
   (rows :initform 24 :accessor screen-rows
         :documentation "The display's height in cells.")
   (extra :initform (cons 0 0) :accessor screen-extra
          :documentation "(x . y): the px of the window, less its margins, that are not
whole cells.  The last column takes the x px, and the rows share the y px,
so that the display reaches the margins: see COLUMN-X and CELL-Y.")
   (frame :initform nil :accessor screen-frame
          :documentation "The last frame the editor published.")
   (applied-frame :initform nil :accessor screen-applied-frame
                  :documentation "The frame the widgets show.")
   (layout :initform (make-instance 'layout) :reader screen-layout)
   (html-frames :initform (make-hash-table :test 'eq) :reader screen-html-frames
                :documentation "The iframe element of each window (its snapshot's ID)
that shows an HTML page, once it is on the page.")
   (widgets :initform (make-hash-table :test 'equal) :reader screen-widgets
            :documentation "The widget of each ID of a box (see FRAME-BOXES), once its
element is on the page.")
   (focused-widget :initform nil :accessor screen-focused-widget
                   :documentation "The widget that has the keys, or NIL for the background.")
   (apply-requested :initform nil :accessor screen-apply-requested)
   (resize-behind :initform nil :accessor screen-resize-behind
                  :documentation "True while the editor has not laid out the display for
a resize that the window's thread stopped waiting for: it is busy.")
   (wake :initform nil :accessor screen-wake
         :documentation "The function that wakes the window's event loop.")
   (preedit :initform "" :accessor screen-preedit
            :documentation "What an input method composes, not typed yet.")
   (typed-key-character :initform nil :accessor screen-typed-key-character
                        :documentation "The character of the key sent last with Ctrl or Alt:
the text the window may give for it after is not typed.")
   (pressed-button :initform nil :accessor screen-pressed-button)
   (pointer-cell :initform nil :accessor screen-pointer-cell)
   (wheel :initform (cons 0 0) :accessor screen-wheel
          :documentation "The px of wheel events not scrolled yet, (dx . dy)."))
  (:documentation "Lem's display in the Stele window: the background's native
object, and what the widgets share."))

(defclass widget ()
  ((screen :initarg :screen :reader widget-screen)
   (id :initarg :id :reader widget-id
       :documentation "The ID of its box: its window's view, or (view . :modeline)
for the bar of the window's modeline.")
   (element :initarg :element :reader widget-element)
   (box :initform nil :accessor widget-box
        :documentation "(id left top width height) of its element, as the layout says.")
   (left :initform 0 :accessor widget-left)
   (top :initform 0 :accessor widget-top)
   (snapshot :initform nil :accessor widget-snapshot)
   (frame :initform nil :accessor widget-frame
          :documentation "The frame whose colors the widget paints with."))
  (:documentation "The native object of the element of one of Lem's windows,
or of the bar of its modeline.  LEFT and TOP are where its element is on
the page, in px."))

(defun make-screen (start-function &key font-family font-size line-spacing input-function
                                        variable-font-family)
  "Return a screen that calls START-FUNCTION when it first knows its size,
and INPUT-FUNCTION (see the slot) before each input."
  (make-instance 'screen
                 :start-function start-function
                 :input-function input-function
                 :variable-font-family variable-font-family
                 :font-family font-family
                 :font-size (or font-size *default-font-size*)
                 :line-spacing (or line-spacing *default-line-spacing*)))

;;; Threads

(defun post-to-screen (screen function)
  "Have FUNCTION called on the window's thread, soon.  Any thread."
  (platform:post function)
  ;; Clairn's loop notices what is posted when it wakes; another thread
  ;; wakes it with the function that its window binds while it runs.
  (let ((wake (screen-wake screen)))
    (when wake (funcall wake))))

(defun call-on-screen (screen function &key (timeout 1))
  "Call FUNCTION on the window's thread and return its value, or NIL if it
did not return within TIMEOUT seconds.  From another thread."
  (let ((semaphore (bt2:make-semaphore))
        (result nil))
    (post-to-screen screen
                    (lambda ()
                      (unwind-protect (setf result (funcall function))
                        (bt2:signal-semaphore semaphore))))
    (and (bt2:wait-on-semaphore semaphore :timeout timeout)
         result)))

(defun publish-frame (screen frame)
  "Show FRAME on SCREEN.  The editor thread calls it; FRAME is not changed after."
  (setf (screen-frame screen) frame)
  (unless (screen-apply-requested screen)
    (setf (screen-apply-requested screen) t)
    (post-to-screen screen
                    (lambda ()
                      (setf (screen-apply-requested screen) nil)
                      (apply-frame screen)))))

;;; Fonts and cells

(defun font-families (screen)
  (let ((family (screen-font-family screen)))
    (if family
        (list family :monospace)
        (list :monospace))))

(defun register-icon-fonts ()
  "Give Clairn the icon fonts, each the font of the family of its file's
name (a missing file is skipped).  The window's thread, once."
  (unless *icon-fonts-registered*
    (setf *icon-fonts-registered* t)
    (dolist (name *icon-fonts*)
      (let ((pathname (merge-pathnames name *icon-font-directory*)))
        (when (probe-file pathname)
          (platform:register-web-font
           name
           (alexandria:read-file-into-byte-vector pathname)
           1 1000 nil))))))

(defun run-font (screen font bold &key italic scale)
  "The font of a run whose FONT (see view:run-font) is FONT, BOLD, ITALIC, at
SCALE (NIL: the display's size).  The window's thread."
  (if (and (null font) (not italic) (not scale))
      (if bold (cdr (screen-fonts screen)) (car (screen-fonts screen)))
      (let* ((fonts (screen-other-fonts screen))
             (icon (and font (not (eq :variable font))))
             (bold (and bold (not icon)))
             (key (list font bold (and italic (not icon)) scale)))
        (or (gethash key fonts)
            (setf (gethash key fonts)
                  (native:native-font (cond ((eq :variable font)
                                             (let ((family (screen-variable-font-family screen)))
                                               (if family (list family :sans-serif) (list :sans-serif))))
                                            (icon (list font))
                                            (t (font-families screen)))
                                      (* (screen-font-size screen) (or scale 1))
                                      :weight (if bold 700 400)
                                      :italic (and italic (not icon))))))))

(defun char-advance (screen character)
  "How far CHARACTER advances proportional text, in cells.  The editor
thread: the fonts are the window's thread's, which measures printable
ASCII when it opens them, and another character the first time it is
asked for (the editor waits for it); the advances are kept."
  (let ((advances (screen-advances screen)))
    (or (gethash character advances)
        (setf (gethash character advances)
              (or (call-on-screen
                   screen
                   (lambda ()
                     (ensure-fonts screen)
                     (measure-advance screen character)))
                  ;; (the window did not answer: as the display's font)
                  (lem:char-width character 0))))))

(defun open-fonts (screen)
  "Open the fonts of SCREEN and measure its cells: a row is the font's line
and the room that the line spacing adds, half above and half below.  The
window's thread."
  (register-icon-fonts)
  (clrhash (screen-other-fonts screen))
  (let* ((families (font-families screen))
         (size (screen-font-size screen))
         (regular (native:native-font families size))
         (bold (native:native-font families size :weight 700))
         (ascent (platform:font-ascent regular))
         (line (ceiling (+ ascent
                           (platform:font-descent regular)
                           (platform:font-line-gap regular))))
         (cell-height (max line (round (* line (screen-line-spacing screen))))))
    (setf (screen-fonts screen) (cons regular bold)
          (screen-cell-width screen) (platform:text-width regular "0" 0 1)
          (screen-cell-height screen) cell-height
          (screen-baseline screen) (round (+ ascent (/ (- cell-height line) 2))))
    ;; the editor finds the advances of printable ASCII measured: it does
    ;; not wait for the window for them (a new table, whole when it is set)
    (let ((advances (make-hash-table)))
      (loop :for code :from 32 :below 127
            :for character := (code-char code)
            :do (setf (gethash character advances) (measure-advance screen character)))
      (setf (screen-advances screen) advances))))

(defun cell-size (screen)
  "The px of a cell of SCREEN: its width and its height (two values).  Any
thread: the window's thread sets them when it opens the fonts."
  (values (screen-cell-width screen) (screen-cell-height screen)))

(defun measure-advance (screen character)
  "How far CHARACTER advances proportional text, in cells.  The window's thread."
  (/ (platform:text-width (run-font screen :variable nil) (string character) 0 1)
     (screen-cell-width screen)))

(defun ensure-fonts (screen)
  (unless (screen-fonts screen)
    (open-fonts screen)))

(defun column-x (screen column)
  "The px, not rounded, of the left edge of COLUMN on the page.  The right
edge of the display (COLUMN past the last one) is at the right margin: the
last column takes the px that are not a whole cell."
  (+ (car *margin*)
     (* column (screen-cell-width screen))
     (if (<= (screen-columns screen) column) (car (screen-extra screen)) 0)))

(defun cell-x (screen column)
  "The px of the left edge of COLUMN on the page."
  (round (column-x screen column)))

(defun cell-y (screen row)
  "The px of the top edge of ROW on the page.  The rows share the px of the
window that are not whole rows, one each, so the last row ends at the
bottom margin, and no gap is left anywhere: a row is a cell high or a px
more."
  (let ((rows (max 1 (screen-rows screen))))
    (+ (cdr *margin*)
       (* row (screen-cell-height screen))
       (floor (* (min row rows) (cdr (screen-extra screen))) rows))))

(defun row-bottom (screen row)
  "The px of the bottom edge of ROW on the page."
  (cell-y screen (1+ row)))

(defun pixel-cell (screen x y)
  "The (column . row) of the cell at X, Y px of the page.  A px beyond the
display belongs to the cell nearest to it."
  (let* ((columns (screen-columns screen))
         (rows (screen-rows screen))
         (guess (max 0 (min (1- rows)
                            (floor (- y (cdr *margin*)) (screen-cell-height screen))))))
    (cons (max 0 (min (1- columns)
                      (floor (- x (car *margin*)) (screen-cell-width screen))))
          ;; the row is at most GUESS (rows are a cell high or more)
          (loop :for row :downfrom guess :above 0
                :when (<= (cell-y screen row) y)
                  :return row
                :finally (return 0)))))

(defun grid-size (screen width height)
  "The columns and the rows of cells in WIDTH x HEIGHT px, less the
margins, and the px left over, (x . y)."
  (let* ((width (- width (* 2 (car *margin*))))
         (height (- height (* 2 (cdr *margin*))))
         (columns (max 1 (floor width (screen-cell-width screen))))
         (rows (max 1 (floor height (screen-cell-height screen)))))
    (values columns
            rows
            ;; (whole px: the sizes given are floats)
            (cons (max 0 (floor (- width (* columns (screen-cell-width screen)))))
                  (max 0 (floor (- height (* rows (screen-cell-height screen)))))))))

(defun resize-screen (screen width height)
  "The window is now WIDTH x HEIGHT px; its page is not laid out yet.  When
the number of cells changes, have the editor lay the display out again and,
if it does within *RESIZE-WAIT*, show its frame at once: the page is then
drawn once at the new size, with what the editor shows at that size, not
first with the windows where they were.  While the editor is busy (it did
not lay out in time for an earlier resize), the window does not wait for
it.  The window's thread."
  (when (and (screen-element screen) (null (screen-start-function screen)))
    (ensure-fonts screen)
    (multiple-value-bind (columns rows extra) (grid-size screen width height)
      (cond
        ((and (= columns (screen-columns screen))
              (= rows (screen-rows screen)))
         ;; the same cells: only the edges move
         (unless (equalp extra (screen-extra screen))
           (setf (screen-extra screen) extra)
           (apply-frame screen)
           (stele/ui:flush)))
        (t
        (setf (screen-columns screen) columns
              (screen-rows screen) rows
              (screen-extra screen) extra)
        (let ((semaphore (bt2:make-semaphore))
              (behind (screen-resize-behind screen)))
          (lem:send-event (lambda ()
                            (unwind-protect (lem:update-on-display-resized)
                              (setf (screen-resize-behind screen) nil)
                              (bt2:signal-semaphore semaphore))))
          (cond ((or behind
                     (not (bt2:wait-on-semaphore semaphore :timeout *resize-wait*)))
                 (setf (screen-resize-behind screen) t))
                (t
                 (apply-frame screen)
                 ;; the widgets' new places on the page before it is laid
                 ;; out for the new size: laid out and painted once
                 (stele/ui:flush)))))))))

(defun update-grid (screen width height)
  "Fit the display to WIDTH x HEIGHT px, less the margins.  Start the editor
the first time; after, tell it when the number of cells changed (when
RESIZE-SCREEN did not already)."
  (multiple-value-bind (columns rows extra) (grid-size screen width height)
   (let ((start (screen-start-function screen)))
    (cond (start
           (setf (screen-columns screen) columns
                 (screen-rows screen) rows
                 (screen-extra screen) extra
                 (screen-start-function screen) nil)
           ;; The first paint is before the window is shown.  The editor
           ;; starts once it is: starting it while SDL makes the window on
           ;; Wayland sometimes lost the connection to the compositor.
           (post-to-screen screen start))
          ((or (/= columns (screen-columns screen))
               (/= rows (screen-rows screen)))
           (setf (screen-columns screen) columns
                 (screen-rows screen) rows
                 (screen-extra screen) extra)
           (lem:send-event (lambda () (lem:update-on-display-resized))))
          ((not (equalp extra (screen-extra screen)))
           ;; the same cells: the edges move (not while the page is painted)
           (setf (screen-extra screen) extra)
           (post-to-screen screen (lambda () (apply-frame screen))))))))

;;; Where the widgets are

(defun snapshot-total-height (snapshot)
  "The rows of SNAPSHOT's window, with its modeline."
  (+ (snapshot-height snapshot) (if (snapshot-use-modeline snapshot) 1 0)))

(defun bordered-p (snapshot)
  (and (eq :floating (snapshot-kind snapshot))
       (snapshot-border snapshot)
       (< 0 (snapshot-border snapshot))))

(defun separated-p (snapshot)
  "True when SNAPSHOT's window has another on its left: the column left of
it is the line between them, which its widget draws."
  (and (eq :tile (snapshot-kind snapshot))
       (< 0 (snapshot-x snapshot))))

(defun snapshot-box (screen snapshot)
  "The (id left top width height kind) in px of the widget of SNAPSHOT: its
cells, the border around them (a cell on the left and the right, half a
cell above and below, where Lem leaves a row between two floating windows),
and the line on its left."
  (let* ((x (snapshot-x snapshot))
         (y (snapshot-y snapshot))
         (left (cell-x screen (if (separated-p snapshot) (1- x) x)))
         (top (cell-y screen y))
         (right (cell-x screen (+ x (snapshot-width snapshot))))
         (bottom (cell-y screen (+ y (snapshot-total-height snapshot)))))
    (when (bordered-p snapshot)
      (let ((side (round (screen-cell-width screen)))
            ;; (less a few px: two cards one above the other do not touch)
            (half-height (max 0 (- (floor (screen-cell-height screen) 2) 3))))
        (decf left side)
        (decf top half-height)
        (incf right side)
        (incf bottom half-height)))
    (list (snapshot-id snapshot) left top (- right left) (- bottom top)
          (if (bordered-p snapshot) (snapshot-border-shape snapshot) (snapshot-kind snapshot)))))

(defun own-modeline-p (snapshot)
  "True when SNAPSHOT's window has a modeline that is a widget of its own,
over the window's last row: all but those of floating windows with a
border, which have it inside their card."
  (and (snapshot-use-modeline snapshot)
       (not (bordered-p snapshot))))

(defun modeline-id (id)
  (cons id :modeline))

(defun modeline-id-p (id)
  (and (consp id) (eq :modeline (cdr id))))

(defun window-id (id)
  "The ID of the window of the box ID (a window's or its modeline's)."
  (if (modeline-id-p id) (car id) id))

(defun separator-x (screen column)
  "The px of the line between side-by-side windows, drawn in COLUMN."
  (+ (cell-x screen column) (floor (screen-cell-width screen) 2)))

(defun modeline-box (screen snapshot current)
  "The (id left top width height kind radii) in px of the bar of SNAPSHOT's
modeline: its row, as wide as the window and, for a tiled window, out to
the window's edges and to the lines between side-by-side windows, with no
gap beside it.  RADII are those of its corners (top-left top-right
bottom-right bottom-left): square where it meets the window's edges.
CURRENT: the current window's."
  (let* ((x (snapshot-x snapshot))
         (end (+ x (snapshot-width snapshot)))
         (row (+ (snapshot-y snapshot) (snapshot-height snapshot)))
         (tile (eq :tile (snapshot-kind snapshot)))
         (left (cond ((not tile) (cell-x screen x))
                     ((zerop x) 0)
                     (t (1+ (separator-x screen (1- x))))))
         (right (cond ((not tile) (cell-x screen end))
                      ((<= (screen-columns screen) end)
                       (+ (cell-x screen end) (car *margin*)))
                      (t (separator-x screen end))))
         (top (cell-y screen row)))
    (list (modeline-id (snapshot-id snapshot))
          left
          top
          (- right left)
          (- (row-bottom screen row) top)
          (if current :modeline-current :modeline)
          ;; square at the window's edges, which it meets
          (let ((left-radius (if (and tile (zerop x)) 0 *modeline-radius*))
                (right-radius (if (and tile (<= (screen-columns screen) end)) 0 *modeline-radius*)))
            (list left-radius right-radius right-radius left-radius)))))

(defun html-id (id)
  (cons id :html))

(defun html-box (screen snapshot)
  "The (id left top width height :html html) in px of the iframe over the
rows of SNAPSHOT's window, which shows its HTML page."
  (let* ((x (snapshot-x snapshot))
         (y (snapshot-y snapshot))
         (left (cell-x screen x))
         (top (cell-y screen y)))
    (list (html-id (snapshot-id snapshot))
          left
          top
          (- (cell-x screen (+ x (snapshot-width snapshot))) left)
          (- (cell-y screen (+ y (snapshot-height snapshot))) top)
          :html
          (snapshot-html snapshot))))

(defun frame-boxes (screen frame)
  "The boxes of FRAME's widgets from the bottom up, each (box . snapshot):
the windows, the HTML pages over the windows that show one, then the
modelines that are widgets of their own (above the windows, so their
shadows fall on the windows below them), the floating windows on top."
  (flet ((floating-p (snapshot) (eq :floating (snapshot-kind snapshot))))
    (let ((windows '())
          (modelines '())
          (floating '()))
      (dolist (snapshot (frame-snapshots frame))
        (let ((window (cons (snapshot-box screen snapshot) snapshot))
              (html (and (snapshot-html snapshot)
                         (cons (html-box screen snapshot) snapshot)))
              (modeline (and (own-modeline-p snapshot)
                             (cons (modeline-box screen snapshot
                                                 (eq (snapshot-id snapshot)
                                                     (frame-current frame)))
                                   snapshot))))
          (cond ((floating-p snapshot)
                 (push window floating)
                 (when html (push html floating))
                 (when modeline (push modeline floating)))
                (t
                 (push window windows)
                 (when html (push html windows))
                 (when modeline (push modeline modelines))))))
      (append (nreverse windows) (nreverse modelines) (nreverse floating)))))

(defun same-modeline-p (old new)
  "True when the snapshots OLD and NEW show the same modeline at the same place."
  (and old
       (eql (snapshot-x old) (snapshot-x new))
       (eql (snapshot-y old) (snapshot-y new))
       (eql (snapshot-width old) (snapshot-width new))
       (eql (snapshot-height old) (snapshot-height new))
       (eq (snapshot-modeline old) (snapshot-modeline new))))

(defun same-rows-p (old new)
  "True when the snapshots OLD and NEW show the same: the same place and the
same rows, which the editor makes anew whenever it draws them."
  (and old
       (eq (snapshot-kind old) (snapshot-kind new))
       (eql (snapshot-x old) (snapshot-x new))
       (eql (snapshot-y old) (snapshot-y new))
       (eql (snapshot-width old) (snapshot-width new))
       (eql (snapshot-height old) (snapshot-height new))
       (eq (snapshot-use-modeline old) (snapshot-use-modeline new))
       (eql (snapshot-border old) (snapshot-border new))
       (eq (snapshot-border-shape old) (snapshot-border-shape new))
       ;; (a modeline of its own is another widget's)
       (or (own-modeline-p new)
           (eq (snapshot-modeline old) (snapshot-modeline new)))
       (= (length (snapshot-lines old)) (length (snapshot-lines new)))
       (every #'eq (snapshot-lines old) (snapshot-lines new))
       (equalp (snapshot-heights old) (snapshot-heights new))))

(defun same-look-p (old new)
  "True when the frames OLD and NEW paint with the same colors and cursor shape."
  (and old
       (equalp (frame-foreground old) (frame-foreground new))
       (equalp (frame-background old) (frame-background new))
       (eq (frame-cursor-type old) (frame-cursor-type new))
       (equalp (frame-separator old) (frame-separator new))
       (equalp (frame-border old) (frame-border new))
       (equalp (frame-tabs old) (frame-tabs new))))

(defun modeline-widget-p (widget)
  (modeline-id-p (widget-id widget)))

(defun current-widget-p (widget frame)
  "True when WIDGET is the current window's, or its modeline's."
  (eq (window-id (widget-id widget)) (frame-current frame)))

(defun widget-repaint (widget)
  (native:native-invalidate (widget-element widget)))

(defun update-widget (widget box snapshot frame)
  "Have WIDGET, whose element is at BOX, show SNAPSHOT of FRAME; paint it
again when that changes what it shows."
  (destructuring-bind (id left top width height kind &optional radii) box
    (declare (ignore id width height kind radii))
    (setf (widget-box widget) box
          (widget-left widget) left
          (widget-top widget) top))
  (let ((old-snapshot (widget-snapshot widget))
        (old-frame (widget-frame widget)))
    (setf (widget-snapshot widget) snapshot
          (widget-frame widget) frame)
    (unless (and (if (modeline-widget-p widget)
                     (same-modeline-p old-snapshot snapshot)
                     (same-rows-p old-snapshot snapshot))
                 (same-look-p old-frame frame)
                 (eq (current-widget-p widget old-frame) (current-widget-p widget frame)))
      (widget-repaint widget))))

(defun focus-background (screen)
  (when (screen-element screen)
    (stele/ui:node-call (screen-backend screen) (screen-element screen) "focus")))

(defun forget-widgets (screen frame)
  "Forget the widgets of the windows FRAME no longer has.  When one had the
keys, the background takes them."
  (let ((ids (mapcar (lambda (pair) (first (car pair)))
                     (frame-boxes screen frame))))
    (loop :for widget :being :the :hash-values :of (screen-widgets screen)
          :unless (member (widget-id widget) ids :test #'equal)
            :collect widget :into gone
          :finally (dolist (widget gone)
                     (remhash (widget-id widget) (screen-widgets screen))
                     (when (eq widget (screen-focused-widget screen))
                       (setf (screen-focused-widget screen) nil)
                       (focus-background screen))))
    (loop :for id :being :the :hash-keys :of (screen-html-frames screen)
          :unless (member (html-id id) ids :test #'equal)
            :collect id :into gone
          :finally (dolist (id gone)
                     (remhash id (screen-html-frames screen))))))

(defun html-ids (boxes)
  (loop :for box :in boxes
        :when (eq :html (sixth box))
          :collect (first box)))

(defun put-html-frames (screen)
  "Put the iframes of the new HTML pages on the page now, with the page's
window current.  Clairn makes the WindowProxy of a frame put on the page
with the realm of the window that is current: Stele's update after the
events has none, and fails (\"The value NIL is not of type REALM\",
cxxxr/clairn#314)."
  (let ((stele/ui:*backend* (screen-backend screen)))
    (clairn/script:with-window ((stele/backend:backend-window (screen-backend screen)))
      (stele/ui:flush))))

(defun apply-frame (screen)
  "Show the last frame the editor published: set the layout (Stele puts the
elements of new widgets on the page, takes those of the windows gone, and
moves the others), and give each widget its window.  The window's thread."
  (let ((frame (screen-frame screen)))
    (when (and frame (screen-element screen))
      (ensure-fonts screen)
      (unless (same-look-p (screen-applied-frame screen) frame)
        ;; the background shows the display's background color
        (native:native-invalidate (screen-element screen)))
      (setf (screen-applied-frame screen) frame)
      (let* ((pairs (frame-boxes screen frame))
             (boxes (mapcar #'car pairs))
             (layout (screen-layout screen)))
        (loop :for (box . snapshot) :in pairs
              :for widget := (gethash (first box) (screen-widgets screen))
              :when widget
                :do (update-widget widget box snapshot frame))
        (unless (equal boxes (layout-entries layout))
          (let ((new-html (set-difference (html-ids boxes) (html-ids (layout-entries layout))
                                          :test #'equal)))
            (setf (layout-entries layout) boxes)
            (when new-html
              (put-html-frames screen))))
        (forget-widgets screen frame)))))

(defun mount-widget (screen id element)
  "ELEMENT is on the page for the window ID: make it that window's widget."
  (let ((widget (make-instance 'widget :screen screen :id id :element element))
        (frame (screen-applied-frame screen)))
    (setf (gethash id (screen-widgets screen)) widget)
    (native:attach-native-element element widget)
    (let ((pair (and frame (find id (frame-boxes screen frame)
                                 :key (lambda (pair) (first (car pair)))
                                 :test #'equal))))
      (when pair
        (update-widget widget (car pair) (cdr pair) frame)))))

(defun prompt-for-color (screen continuation)
  "Ask for a color in a dialog of the page, and call CONTINUATION with it
(a string such as \"#3366cc\") or NIL when it is cancelled, on the window's
thread; the display has the keys again after.  Any thread."
  (post-to-screen
   screen
   (lambda ()
     (let ((stele/ui:*backend* (screen-backend screen)))
       (stele/ui:prompt-for-color
        "Color"
        :continuation (lambda (color okp)
                        (focus-background screen)
                        (funcall continuation (and okp color))))
       ;; the keys go to the dialog while it is open
       (let ((widget (screen-focused-widget screen)))
         (stele/ui:node-call (screen-backend screen)
                             (if widget (widget-element widget) (screen-element screen))
                             "blur"))
       (stele/ui:flush)))))

(defun change-font (screen &key (family (screen-font-family screen)) (size (screen-font-size screen)))
  "Draw SCREEN with the font FAMILY (NIL: the system's monospace) at SIZE
px.  The window's thread.  The cells change: the size of the display, and
the places and pictures of the widgets, too."
  (setf (screen-font-family screen) family
        (screen-font-size screen) size
        (screen-fonts screen) nil)
  (when (screen-element screen)
    (native:native-invalidate (screen-element screen))
    (apply-frame screen)
    (loop :for widget :being :the :hash-values :of (screen-widgets screen)
          :do (widget-repaint widget))))

;;; Painting.  A widget paints in the px of its element: those of the page
;;; less its LEFT and TOP.

(defun rgb (color frame)
  "COLOR as Clairn takes it, (r g b).  COLOR is a lem:color, :foreground,
:background, or (:mix color-1 color-2 share): SHARE of COLOR-1 over COLOR-2."
  (if (and (consp color) (eq :mix (first color)))
      (destructuring-bind (color-1 color-2 share) (rest color)
        (mapcar (lambda (a b) (round (+ (* share a) (* (- 1 share) b))))
                (rgb color-1 frame)
                (rgb color-2 frame)))
      (let ((color (case color
                     (:foreground (frame-foreground frame))
                     (:background (frame-background frame))
                     (otherwise color))))
        (list (lem:color-red color) (lem:color-green color) (lem:color-blue color)))))

(defun local-x (widget column)
  (- (cell-x (widget-screen widget) column) (widget-left widget)))

(defun local-y (widget row)
  (- (cell-y (widget-screen widget) row) (widget-top widget)))

(defun local-row-bottom (widget row)
  (- (row-bottom (widget-screen widget) row) (widget-top widget)))

(defun simple-text-p (string)
  "True when each character of STRING is a printable ASCII character: the
monospace font draws them one cell apart.  Others are drawn cell by cell."
  (every (lambda (character) (char<= #\Space character #\~)) string))

(defun text-baseline (widget row &key (height 1) (scale 1))
  "The px of the baseline of the text of ROW, in the px of WIDGET.  A row
HEIGHT rows high, or with text of SCALE (the largest of its text), has its
text on its bottom, as low as the text of that SCALE is in a row of its own."
  (let ((screen (widget-screen widget)))
    (if (and (= height 1) (= scale 1))
        (+ (local-y widget row) (screen-baseline screen))
        (- (local-y widget (+ row height))
           (round (* scale (- (screen-cell-height screen) (screen-baseline screen))))))))

(defun paint-text (widget string column row color bold
                   &key (dy 0) font italic scale (baseline (text-baseline widget row)))
  "Draw STRING from the cell COLUMN of ROW in COLOR on BASELINE (px of
WIDGET), DY px lower, in FONT (see view:run-font), ITALIC, at SCALE (NIL:
the display's size).  The display's font draws characters other than
printable ASCII a cell or two apart (SCALE times), as Lem lays them out;
the proportional font draws the string as it is."
  (let* ((screen (widget-screen widget))
         (opened (run-font screen font bold :italic italic :scale scale))
         (baseline (+ baseline dy)))
    (flet ((x (cell) (- (column-x screen cell) (widget-left widget))))
      (if (or (simple-text-p string) (eq :variable font))
          (native:native-text (x column) baseline string opened color)
          (loop :with cell := column
                :for character :across string
                :do (native:native-text (x cell) baseline (string character) opened color)
                    (incf cell (* (or scale 1) (lem:string-width (string character)))))))))

(defun paint-cells (widget column row width height color)
  "Fill WIDTH x HEIGHT cells from COLUMN, ROW with COLOR, on whole px so
that the rectangles side by side leave no seam."
  (let ((x (local-x widget column))
        (y (local-y widget row)))
    (native:native-rect x y (- (local-x widget (+ column width)) x)
                        (- (if (= height 1)
                               (local-row-bottom widget row)
                               (local-y widget (+ row height)))
                           y)
                        color)))

(defun paint-line-under (widget column row width color &key (baseline (text-baseline widget row)))
  "The line under the text of WIDTH cells from COLUMN, ROW, on BASELINE."
  (let ((x (local-x widget column)))
    (native:native-rect x
                        (+ baseline 2)
                        (- (local-x widget (+ column width)) x)
                        1
                        color)))

(defun paint-line-through (widget column width color baseline scale)
  "The line through the text of WIDTH cells from COLUMN, on BASELINE, at
SCALE: about the middle of its small letters."
  (let ((x (local-x widget column)))
    (native:native-rect x
                        (- baseline (round (* 0.3 scale (screen-baseline (widget-screen widget)))))
                        (- (local-x widget (+ column width)) x)
                        (max 1 (round scale))
                        color)))

(defun paint-cursor-bar (widget column row color cursor-type &optional (height 1))
  (let ((x (local-x widget column))
        (bottom (if (= height 1)
                    (local-row-bottom widget row)
                    (local-y widget (+ row height)))))
    (if (eq :bar cursor-type)
        (native:native-rect x (local-y widget row) 2 (- bottom (local-y widget row)) color)
        (native:native-rect x (- bottom 2) (- (local-x widget (1+ column)) x) 2 color))))

(defun paint-image (widget run column row)
  "Draw the image of RUN in its cells from COLUMN of ROW: its width, and as
many rows as it is high (a fraction), from the top of the row."
  (let* ((screen (widget-screen widget))
         (x (local-x widget column))
         (y (local-y widget row)))
    (native:native-image x y
                         (max 1 (- (local-x widget (+ column (view:run-width run))) x))
                         (max 1 (round (* (view:run-height run) (screen-cell-height screen))))
                         (view:image-native (view:run-image run)))))

(defun row-scale (runs)
  "The largest size of the text of RUNS (1 for the display's)."
  (loop :for run :in runs
        :maximize (or (view:run-scale run) 1)))

(defun cursor-bar-run-p (run frame)
  "True when RUN is the cursor, drawn as a bar or an underline: the run
then has the colors of the text around it."
  (and (view:run-cursor run)
       (not (eq :box (frame-cursor-type frame)))))

(defun paint-run-background (widget run x y frame &key (height 1))
  "Fill the cells of RUN of the row Y, HEIGHT rows high, of a view whose
left edge is the cell X, with its background."
  (let ((width (view:run-width run)))
    (when (< 0 width)
      (paint-cells widget (+ x (view:run-column run)) y width height
                   (rgb (if (cursor-bar-run-p run frame) :background (view:run-background run))
                        frame)))))

(defun paint-run-foreground (widget run x y frame &key (height 1) (baseline (text-baseline widget y)))
  "Draw the text or the image of RUN of the row Y, HEIGHT rows high, of a
view whose left edge is the cell X, its text on BASELINE (px of WIDGET), and
the lines under and through it, and a cursor bar."
  (let* ((column (+ x (view:run-column run)))
         (width (view:run-width run))
         (string (view:run-string run))
         (scale (view:run-scale run))
         (cursor-bar-p (cursor-bar-run-p run frame))
         (foreground (rgb (if cursor-bar-p :foreground (view:run-foreground run)) frame)))
    (when (< 0 width)
      (cond ((view:run-image run)
             (paint-image widget run column y))
            ((and string (< 0 (length string)))
             (paint-text widget string column y foreground (view:run-bold run)
                         :font (view:run-font run)
                         :italic (view:run-italic run)
                         :scale scale
                         :baseline baseline)))
      (when (view:run-underline run)
        (paint-line-under widget column y width (rgb (view:run-underline run) frame)
                          :baseline baseline))
      (when (view:run-strike run)
        (paint-line-through widget column width (rgb (view:run-strike run) frame)
                            baseline (or scale 1)))
      (when cursor-bar-p
        (paint-cursor-bar widget column y (rgb (view:run-background run) frame)
                          (frame-cursor-type frame) height)))))

(defun paint-run (widget run x y frame)
  "Paint RUN of the row Y of a view whose left edge is the cell X."
  (paint-run-background widget run x y frame)
  (paint-run-foreground widget run x y frame))

(defun paint-row (widget runs x row height frame)
  "Paint the RUNS of ROW, HEIGHT rows high, of a view whose left edge is the
cell X: their backgrounds, then their text, so that a glyph wider than its
cells (☐, some symbols of a fallback font) is not covered by the background
of the run after it."
  (let ((baseline (text-baseline widget row :height height :scale (row-scale runs))))
    (dolist (run runs)
      (paint-run-background widget run x row frame :height height))
    (dolist (run runs)
      (paint-run-foreground widget run x row frame :height height :baseline baseline))))

(defun paint-border (width height snapshot frame)
  "Draw the frame of a floating window at the edges of its widget, WIDTH x
HEIGHT px: a card with rounded corners and a thin border, which the page
shadows (*css* of stele.lisp).  A window with the :left-border shape (as a
line of documentation beside the text) has a line on its left only."
  (let ((border (rgb (frame-border frame) frame))
        (background (rgb :background frame)))
    (cond ((eq :left-border (snapshot-border-shape snapshot))
           (native:native-rect 0 0 width height background)
           (native:native-rect 0 0 2 height border))
          (t
           (native:native-rrect 0 0 width height border *corner-radius*)
           (native:native-rrect 1 1 (- width 2) (- height 2) background (1- *corner-radius*))))))

(defun paint-separator (widget snapshot frame)
  "Draw the line in the column left of the window, which the widget has."
  (let* ((column (1- (snapshot-x snapshot)))
         (row (snapshot-y snapshot))
         (height (snapshot-total-height snapshot))
         (colors (frame-separator frame)))
    (paint-cells widget column row 1 height (rgb (cdr colors) frame))
    (native:native-rect (- (separator-x (widget-screen widget) column) (widget-left widget))
                        (local-y widget row)
                        1
                        (- (local-y widget (+ row height)) (local-y widget row))
                        (rgb (car colors) frame))))

(defun call-with-rounded-clip (x y width height radius function)
  "Call FUNCTION, what it paints clipped to the box X Y WIDTH HEIGHT with
corners of RADIUS px, or of the radii (top-left top-right bottom-right
bottom-left) when RADIUS is a list (a layer of Clairn's display list)."
  (flet ((px (n) (float n 1d0)))
    (native:native-item (vector :layer (px x) (px y) (px width) (px height)
                                (if (listp radius)
                                    (mapcar #'px radius)
                                    (make-list 4 :initial-element (px radius)))
                                1d0))
    (unwind-protect (funcall function)
      (native:native-item (vector :unlayer)))))

(defun run-at (runs column)
  "The run of RUNS drawn last over COLUMN, or NIL."
  (find-if (lambda (run)
             (and (<= (view:run-column run) column)
                  (< column (+ (view:run-column run) (view:run-width run)))))
           runs
           :from-end t))

(defun paint-modeline (widget snapshot frame &optional bar (radii *modeline-radius*))
  "Draw the modeline of SNAPSHOT's window as a bar with rounded corners, with
a line of light along its top (brighter for the current window).  BAR is
\(left top width height) in px of WIDGET, the bar's own element, which may
be wider than the window's cells: the segments at the ends then reach its
edges.  Without BAR, the bar fills the modeline's row (in the card of a
floating window).  RADII: of its corners, a px or a list (see
CALL-WITH-ROUNDED-CLIP).  The segments are clipped to the bar."
  (let* ((runs (snapshot-modeline snapshot))
         (column (snapshot-x snapshot))
         (end (+ column (snapshot-width snapshot)))
         (row (+ (snapshot-y snapshot) (snapshot-height snapshot)))
         (cells-left (local-x widget column))
         (cells-right (local-x widget end))
         (left (if bar (first bar) cells-left))
         (top (if bar (second bar) (local-y widget row)))
         (width (if bar (third bar) (- cells-right left)))
         (height (if bar (fourth bar) (- (local-row-bottom widget row) top)))
         (radius (if (listp radii)
                     (mapcar (lambda (r) (min r (floor height 2))) radii)
                     (min radii (floor height 2))))
         (light (cdr (assoc (if (current-widget-p widget frame) :current :other)
                            *modeline-lights*))))
    (when (and runs (< 0 width) (< 0 height))
        (call-with-rounded-clip
         left top width height radius
         (lambda ()
           (flet ((extend (run x1 x2)
                    (when (and run (< x1 x2))
                      (native:native-rect x1 top (- x2 x1) height
                                          (rgb (view:run-background run) frame)))))
             (extend (run-at runs 0) left cells-left)
             (extend (run-at runs (1- (snapshot-width snapshot))) cells-right (+ left width)))
           (dolist (run runs)
             (paint-run widget run column row frame))
           (native:native-rect left top width 1
                               (rgb (list :mix :foreground (view:run-background (first runs)) light)
                                    frame)))))))

(defun tab-share (name)
  (getf *tab-shares* name))

(defun paint-tab (widget run column row active base frame)
  "Draw the tab RUN of frame-multiplexer, from the cell COLUMN of ROW: a
shape with rounded top corners standing on the bottom of the bar, whose
color is BASE.  The ACTIVE tab has the editor's background, which the
windows below have too, and a line of its own color along its top; it
covers the line along the bottom of the bar, so it opens into the windows.
The others stand on that line."
  (let* ((left (local-x widget column))
         (bottom (- (local-row-bottom widget row) (if active 0 1)))
         (top (+ (local-y widget row) *tab-inset*))
         (width (- (local-x widget (+ column (view:run-width run))) left))
         (height (- bottom top))
         (dy (floor *tab-inset* 2)))
    (call-with-rounded-clip
     left top width height (list *tab-radius* *tab-radius* 0 0)
     (lambda ()
       (cond (active
              (native:native-rect left top width height (rgb :background frame))
              (native:native-rect left top width *tab-accent-height*
                                  (rgb (view:run-background run) frame))
              (paint-text widget (view:run-string run) column row (rgb :foreground frame) t
                          :dy dy))
             (t
              (native:native-rect left top width height
                                  (rgb (list :mix :foreground base (tab-share :other-fill)) frame))
              (paint-text widget (view:run-string run) column row
                          (rgb (list :mix :foreground base (tab-share :other-text)) frame)
                          nil
                          :dy dy)))))))

(defun paint-header-row (widget runs x row frame)
  "Draw the row of the header window, where frame-multiplexer has its tabs:
the runs with the backgrounds of its tabs (FRAME-TABS) are drawn as tabs,
the rest is the bar.  A header that is not the tabs is drawn as any row."
  (let* ((tabs (frame-tabs frame))
         (tab-p (lambda (run)
                  (and tabs (view:run-string run)
                       (member (view:run-background run) (list (car tabs) (cdr tabs))
                               :test #'equalp))))
         (bar (find-if (lambda (run) (and (view:run-string run) (not (funcall tab-p run))))
                       runs)))
    (if (not (and tabs bar (some tab-p runs)))
        (dolist (run runs)
          (paint-run widget run x row frame))
        (let ((base (view:run-background bar)))
          (dolist (run runs)
            (unless (funcall tab-p run)
              (paint-run widget run x row frame)))
          (let ((left (local-x widget x)))
            (native:native-rect left (1- (local-row-bottom widget row))
                                (- (local-x widget (+ x (view-width-of-runs runs))) left)
                                1
                                (rgb (list :mix :foreground base (tab-share :rule)) frame)))
          (dolist (run runs)
            (when (funcall tab-p run)
              (paint-tab widget run (+ x (view:run-column run)) row
                         (equalp (view:run-background run) (car tabs))
                         base frame)))))))

(defun view-width-of-runs (runs)
  "The cells from the left edge of the row to the end of its last run."
  (loop :for run :in runs
        :maximize (+ (view:run-column run) (view:run-width run))))

(defun paint-preedit (widget frame)
  "Draw what the input method composes at the cursor, underlined."
  (let ((preedit (screen-preedit (widget-screen widget)))
        (cursor (frame-cursor frame)))
    (when (and cursor (< 0 (length preedit)))
      (let ((width (lem:string-width preedit))
            (column (car cursor))
            (row (cdr cursor)))
        (paint-cells widget column row width 1 (rgb :background frame))
        (paint-text widget preedit column row (rgb :foreground frame) nil)
        (paint-line-under widget column row width (rgb :foreground frame))))))

(defun paint-window (widget width height snapshot frame)
  (let ((x (snapshot-x snapshot))
        (y (snapshot-y snapshot)))
    (when (bordered-p snapshot)
      (paint-border width height snapshot frame))
    (when (separated-p snapshot)
      (paint-separator widget snapshot frame))
    (native:native-clip (local-x widget x) (local-y widget y)
                        (- (local-x widget (+ x (snapshot-width snapshot))) (local-x widget x))
                        (- (local-y widget (+ y (snapshot-total-height snapshot)))
                           (local-y widget y)))
    ;; a row more than one high covers the rows under it, which keep what
    ;; they had (Lem does not draw them) but are not painted
    (loop :with free := y
          :with heights := (snapshot-heights snapshot)
          :for runs :across (snapshot-lines snapshot)
          :for i :from 0
          :for row :from y
          :for height := (if heights (aref heights i) 1)
          :when (<= free row)
            :do (setf free (+ row height))
                (if (eq :header (snapshot-kind snapshot))
                    (paint-header-row widget runs x row frame)
                    (paint-row widget runs x row height frame)))
    (native:native-unclip)
    (when (and (snapshot-use-modeline snapshot) (not (own-modeline-p snapshot)))
      (paint-modeline widget snapshot frame))
    (when (current-widget-p widget frame)
      (paint-preedit widget frame))))

(defmethod native:native-paint ((widget widget) width height)
  (let ((snapshot (widget-snapshot widget))
        (frame (widget-frame widget)))
    (ensure-fonts (widget-screen widget))
    (when (and snapshot frame)
      (if (modeline-widget-p widget)
          (paint-modeline widget snapshot frame (list 0 0 width height)
                          (or (seventh (widget-box widget)) *modeline-radius*))
          (paint-window widget width height snapshot frame)))))

(defmethod native:native-paint ((screen screen) width height)
  (ensure-fonts screen)
  (update-grid screen width height)
  (let ((frame (screen-applied-frame screen)))
    (native:native-rect 0 0 width height (if frame (rgb :background frame) '(0 0 0)))))

(defun caret-rect (screen left top)
  "The cursor's cell (x y w h) in the px of an element at LEFT, TOP, or NIL."
  (let* ((frame (screen-applied-frame screen))
         (cursor (and frame (frame-cursor frame))))
    (when (and cursor (screen-fonts screen))
      (let ((x (cell-x screen (car cursor))))
        (list (- x left)
              (- (cell-y screen (cdr cursor)) top)
              (max 1 (- (cell-x screen (1+ (car cursor))) x))
              (- (row-bottom screen (cdr cursor)) (cell-y screen (cdr cursor))))))))

(defmethod native:native-caret-rect ((widget widget))
  (caret-rect (widget-screen widget) (widget-left widget) (widget-top widget)))

(defmethod native:native-caret-rect ((screen screen))
  (caret-rect screen 0 0))

;;; Events.  Positions are px of the element that got the event: a widget's
;;; are moved by its LEFT and TOP to be the page's.

(defun send-key (key)
  "Give KEY to the editor; C-] interrupts what it does, as in the SDL frontends."
  (if (lem:match-key key :ctrl t :sym "]")
      (lem:send-abort-event (lem:find-editor-thread) nil)
      (lem:send-event key)))

(defun current-widget (screen)
  (let ((frame (screen-applied-frame screen)))
    (and frame (gethash (frame-current frame) (screen-widgets screen)))))

(defun repaint-preedit (screen)
  (let ((widget (current-widget screen)))
    (when widget (widget-repaint widget))))

(defun handle-key (screen name ctrl alt shift)
  (setf (screen-typed-key-character screen) nil)
  (let ((key (keyboard:key-event-to-key name ctrl alt shift)))
    (when key
      (when (= 1 (length (symbol-name name)))
        (setf (screen-typed-key-character screen) (char (symbol-name name) 0)))
      (send-key key))))

(defun handle-text (screen text)
  (let ((typed (shiftf (screen-typed-key-character screen) nil)))
    ;; The window may give the text of a key pressed with Alt after it: that
    ;; key was sent as M-x, the x is not typed.
    (unless (and typed (= 1 (length text)) (char-equal typed (char text 0)))
      (mapc #'send-key (keyboard:text-to-keys text)))
    (unless (string= "" (screen-preedit screen))
      (setf (screen-preedit screen) "")
      (repaint-preedit screen))))

(defun handle-text-editing (screen text)
  (setf (screen-preedit screen) text)
  (repaint-preedit screen))

(defun mouse-button (button)
  (case button
    (1 :button-1)
    (2 :button-2)
    (3 :button-3)
    (4 :button-4)))

(defun pixel-column (screen x)
  "The cells from the display's left edge to X px of the page, a fraction:
Lem's \"pixel\" x of the mouse (lem-if:get-char-width is 1), which places
a click in proportional text."
  (max 0 (/ (- x (car *margin*)) (screen-cell-width screen))))

(defun handle-mouse-down (screen x y button count)
  (let ((button (mouse-button button))
        (cell (pixel-cell screen x y)))
    (when button
      (setf (screen-pressed-button screen) button
            (screen-pointer-cell screen) cell)
      ;; Lem counts in cells here (lem-if:get-char-width is 1), and so do
      ;; its "pixels".
      (lem:receive-mouse-button-down (car cell) (cdr cell)
                                     (pixel-column screen x) (cdr cell)
                                     button count))))

(defun handle-mouse-up (screen x y button)
  (let ((button (mouse-button button))
        (cell (pixel-cell screen x y)))
    (setf (screen-pressed-button screen) nil)
    (when button
      (lem:receive-mouse-button-up (car cell) (cdr cell)
                                   (pixel-column screen x) (cdr cell)
                                   button))))

(defun handle-mouse-move (screen x y)
  (let ((cell (pixel-cell screen x y)))
    (unless (equal cell (screen-pointer-cell screen))
      (setf (screen-pointer-cell screen) cell)
      (lem:receive-mouse-motion (car cell) (cdr cell) (car cell) (cdr cell)
                                (screen-pressed-button screen)))))

(defun handle-wheel (screen dx dy x y)
  "Scroll by whole lines; the px of a fraction of one wait for the next event."
  (let ((wheel (screen-wheel screen))
        (cell (pixel-cell screen x y)))
    (incf (car wheel) dx)
    (incf (cdr wheel) dy)
    (let ((lines-x (truncate (car wheel) *wheel-pixels-per-line*))
          (lines-y (truncate (cdr wheel) *wheel-pixels-per-line*)))
      (decf (car wheel) (* lines-x *wheel-pixels-per-line*))
      (decf (cdr wheel) (* lines-y *wheel-pixels-per-line*))
      (unless (and (zerop lines-x) (zerop lines-y))
        ;; Clairn's dy is positive downward; Lem's wheel-y upward.
        (lem:receive-mouse-wheel (car cell) (cdr cell) (car cell) (cdr cell)
                                 lines-x (- lines-y))))))

(defun handle-event (screen event left top)
  "Handle the window's EVENT given to an element at LEFT, TOP px of the page
\(see clairn/native-element:native-event); true when it was taken."
  (destructuring-bind (kind &rest arguments) event
    (let ((input-function (screen-input-function screen)))
      (when (and input-function (member kind '(:key :text :mouse-down :wheel)))
        (funcall input-function)))
    (case kind
      (:key
       (destructuring-bind (name &optional ctrl alt shift) arguments
         (handle-key screen name ctrl alt shift))
       t)
      (:text (handle-text screen (first arguments)) t)
      (:text-editing (handle-text-editing screen (first arguments)) t)
      (:mouse-down
       (destructuring-bind (x y &optional (button 1) (count 1) &rest modifiers) arguments
         (declare (ignore modifiers))
         (handle-mouse-down screen (+ x left) (+ y top) button count))
       t)
      (:mouse-up
       (destructuring-bind (x y &optional (button 1) &rest modifiers) arguments
         (declare (ignore modifiers))
         (handle-mouse-up screen (+ x left) (+ y top) button))
       t)
      (:mouse-move
       (handle-mouse-move screen (+ (first arguments) left) (+ (second arguments) top))
       t)
      (:wheel
       (destructuring-bind (dx dy x y) arguments
         (handle-wheel screen dx dy (+ x left) (+ y top)))
       t)
      ((:focus :blur) t)
      (otherwise nil))))

(defun call-with-event-errors-logged (event function)
  (handler-case (funcall function)
    (error (condition)
      (log:error "lem-stele: ~A while handling ~S" condition event)
      t)))

(defmethod native:native-event ((widget widget) event)
  (let ((screen (widget-screen widget)))
    (call-with-event-errors-logged
     event
     (lambda ()
       (case (first event)
         (:focus (setf (screen-focused-widget screen) widget))
         (:blur (when (eq widget (screen-focused-widget screen))
                  (setf (screen-focused-widget screen) nil))))
       (handle-event screen event (widget-left widget) (widget-top widget))))))

(defmethod native:native-event ((screen screen) event)
  (call-with-event-errors-logged event (lambda () (handle-event screen event 0 0))))

;;; The page

(defun mount-background (screen element)
  "Make ELEMENT, as large as the page, the background.  The window's thread,
while its loop runs."
  (setf (screen-element screen) element
        (screen-backend screen) stele/ui:*backend*
        ;; Clairn binds the function that wakes its loop while the window
        ;; runs; other threads need it to have what they post run at once.
        (screen-wake screen) clairn/platform/common:*wake-window*)
  (native:attach-native-element element screen)
  ;; the keys go to the display from the start
  (focus-background screen))

(defun widget-class (kind)
  "The classes of the element of a widget of a window of KIND (:tile, :header,
:floating), of a floating window with a border of KIND (:drop-curtain,
:left-border...), or of a modeline's bar (:modeline, :modeline-current),
which the page styles."
  (case kind
    ((:tile :header) "lem-window")
    (:modeline "lem-window lem-modeline")
    (:modeline-current "lem-window lem-modeline lem-current")
    (:floating "lem-window lem-floating")
    (:left-border "lem-window lem-floating lem-aside")
    (otherwise "lem-window lem-floating lem-card")))

(defun js-eval (screen id code &key wait)
  "Run the JavaScript CODE in the page that the window ID (its view) shows,
when it shows one.  With WAIT, wait for it and return its value as a
string (NIL if it did not run).  Any thread but the window's."
  (flet ((run ()
           (let* ((frame (gethash id (screen-html-frames screen)))
                  (window (and frame (getf (clairn/dom:node-plist frame) :content-window))))
             (when window
               (handler-case (clairn/script:window-eval-string window code)
                 (error (condition)
                   (log:error "lem-stele: ~A in js-eval" condition)
                   nil))))))
    (if wait
        (call-on-screen screen #'run)
        (post-to-screen screen #'run))))

(stele/ui:defcomponent lem-html (screen box)
  (destructuring-bind (id left top width height kind html) box
    (declare (ignore kind))
    (:iframe :class "lem-window lem-html"
             ;; (the size as attributes too: the page's scripts, which run
             ;; when the iframe is put on the page, see it)
             :width (princ-to-string width)
             :height (princ-to-string height)
             :srcdoc html
             :style (format nil "left:~Dpx;top:~Dpx;width:~Dpx;height:~Dpx"
                            left top width height)
             :on-mount (lambda (node)
                         (setf (gethash (car id) (screen-html-frames screen)) node)))))

(stele/ui:defcomponent lem-window (screen box)
  (destructuring-bind (id left top width height kind &optional radii) box
    (:div :class (widget-class kind)
          :style (format nil "left:~Dpx;top:~Dpx;width:~Dpx;height:~Dpx~@[;border-radius:~{~Dpx~^ ~}~]"
                         left top width height radii)
          :on-mount (lambda (node) (mount-widget screen id node)))))

(stele/ui:defcomponent lem-screen (screen)
  (:div :class "lem-screen"
        (:div :class "lem-background"
              :on-mount (lambda (node) (mount-background screen node)))
        (mapcar (lambda (box)
                  (stele/ui:keyed (first box)
                                  (if (eq :html (sixth box))
                                      (lem-html screen box)
                                      (lem-window screen box))))
                (layout-entries (screen-layout screen)))))

(defun screen-component (screen)
  "The node of Stele's markup that shows SCREEN, to mount into the page."
  (lem-screen screen))
