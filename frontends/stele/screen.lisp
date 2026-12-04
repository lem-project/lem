(defpackage :lem-stele/screen
  (:use :cl)
  (:local-nicknames (:native :clairn.native-element)
                    (:platform :clairn.platform)
                    (:keyboard :lem-stele/keyboard)
                    (:view :lem-stele/view))
  (:export :screen
           :make-screen
           :screen-columns
           :screen-rows
           :screen-font-family
           :screen-font-size
           :screen-mount
           :frame
           :make-frame
           :snapshot
           :make-snapshot
           :publish-frame
           :post-to-screen
           :call-on-screen
           :change-font))
(in-package :lem-stele/screen)

;;; The screen is the one element of the Stele application's page: a native
;;; element of Clairn (docs/gui-engine.md 5.6 in Clairn), whose picture is
;;; painted by NATIVE-PAINT and which gets the window's events by
;;; NATIVE-EVENT.  It paints the last FRAME that the editor thread gave it.
;;;
;;; Two threads: the window's (Clairn's event loop, the main thread) paints
;;; and takes the events; Lem's editor thread draws the views and publishes
;;; a frame at each lem-if:update-display.  A frame is not changed after it
;;; is published, so the window's thread reads it without a lock.  The
;;; editor thread asks the window's thread to paint by posting a function
;;; to Clairn's loop (POST-TO-SCREEN).

(defparameter *default-font-size* 15)

(defparameter *wheel-pixels-per-line* 100
  "The px of a wheel event (Clairn gives 100 for each notch) that scroll a line.")

(defstruct snapshot
  "A view as a frame shows it: VIEW:VIEW's position, size, rows (a vector of
lists of runs) and modeline (a list of runs, or NIL)."
  kind x y width height use-modeline border border-shape lines modeline)

(defstruct frame
  "What the screen paints: SNAPSHOTS from the bottom up, the display's
FOREGROUND and BACKGROUND (lem:colors), CURSOR (column . row) or NIL, the
CURSOR-TYPE, SEPARATOR, the (foreground . background) of the line between
side-by-side windows, and BORDER, the color of the borders of floating
windows."
  (snapshots '())
  foreground
  background
  (cursor nil)
  (cursor-type :box)
  separator
  border)

(defclass screen ()
  ((element :initform nil :accessor screen-element)
   (start-function :initarg :start-function :accessor screen-start-function
                   :documentation "Called once with no arguments when the screen first
knows its size: starts the editor thread.")
   (font-family :initarg :font-family :initform nil :accessor screen-font-family)
   (font-size :initarg :font-size :initform *default-font-size* :accessor screen-font-size)
   (fonts :initform nil :accessor screen-fonts
          :documentation "(regular . bold), opened on the window's thread.")
   (cell-width :initform 1 :accessor screen-cell-width)
   (cell-height :initform 1 :accessor screen-cell-height)
   (ascent :initform 0 :accessor screen-ascent)
   (columns :initform 80 :accessor screen-columns)
   (rows :initform 24 :accessor screen-rows)
   (frame :initform nil :accessor screen-frame)
   (paint-requested :initform nil :accessor screen-paint-requested)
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
  (:documentation "The native element that shows Lem's display in the Stele window."))

(defun make-screen (start-function &key font-family font-size)
  "Return a screen that calls START-FUNCTION when it first knows its size."
  (make-instance 'screen
                 :start-function start-function
                 :font-family font-family
                 :font-size (or font-size *default-font-size*)))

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

(defun request-paint (screen)
  "Have the screen painted again on the window's thread."
  (unless (screen-paint-requested screen)
    (setf (screen-paint-requested screen) t)
    (post-to-screen screen
                    (lambda ()
                      (setf (screen-paint-requested screen) nil)
                      (when (screen-element screen)
                        (native:native-invalidate (screen-element screen)))))))

(defun publish-frame (screen frame)
  "Show FRAME on SCREEN.  The editor thread calls it; FRAME is not changed after."
  (setf (screen-frame screen) frame)
  (request-paint screen))

;;; Fonts and cells

(defun font-families (screen)
  (let ((family (screen-font-family screen)))
    (if family
        (list family :monospace)
        (list :monospace))))

(defun open-fonts (screen)
  "Open the fonts of SCREEN and measure its cells.  The window's thread."
  (let* ((families (font-families screen))
         (size (screen-font-size screen))
         (regular (native:native-font families size))
         (bold (native:native-font families size :weight 700))
         (ascent (platform:font-ascent regular))
         (descent (platform:font-descent regular)))
    (setf (screen-fonts screen) (cons regular bold)
          (screen-cell-width screen) (platform:text-width regular "0" 0 1)
          (screen-cell-height screen) (ceiling (+ ascent descent (platform:font-line-gap regular)))
          (screen-ascent screen) ascent)))

(defun ensure-fonts (screen)
  (unless (screen-fonts screen)
    (open-fonts screen)))

(defun change-font (screen &key (family (screen-font-family screen)) (size (screen-font-size screen)))
  "Draw SCREEN with the font FAMILY (NIL: the system's monospace) at SIZE
px.  The window's thread.  The cells change: the size of the display too."
  (setf (screen-font-family screen) family
        (screen-font-size screen) size
        (screen-fonts screen) nil)
  (when (screen-element screen)
    (native:native-invalidate (screen-element screen))))

(defun cell-x (screen column)
  (round (* column (screen-cell-width screen))))

(defun cell-y (screen row)
  (* row (screen-cell-height screen)))

(defun pixel-cell (screen x y)
  "The (column . row) of the cell at X, Y px."
  (cons (max 0 (floor x (screen-cell-width screen)))
        (max 0 (floor y (screen-cell-height screen)))))

(defun update-grid (screen width height)
  "Fit the display to WIDTH x HEIGHT px.  Start the editor the first time;
after, tell it when the number of cells changed."
  (let ((columns (max 1 (floor width (screen-cell-width screen))))
        (rows (max 1 (floor height (screen-cell-height screen))))
        (start (screen-start-function screen)))
    (cond (start
           (setf (screen-columns screen) columns
                 (screen-rows screen) rows
                 (screen-start-function screen) nil)
           ;; The first paint is before the window is shown.  The editor
           ;; starts once it is: starting it while SDL makes the window on
           ;; Wayland sometimes lost the connection to the compositor.
           (post-to-screen screen start))
          ((or (/= columns (screen-columns screen))
               (/= rows (screen-rows screen)))
           (setf (screen-columns screen) columns
                 (screen-rows screen) rows)
           (lem:send-event (lambda () (lem:update-on-display-resized)))))))

;;; Painting

(defun rgb (color frame)
  "COLOR (a lem:color, :foreground or :background) as Clairn takes it: (r g b)."
  (let ((color (case color
                 (:foreground (frame-foreground frame))
                 (:background (frame-background frame))
                 (otherwise color))))
    (list (lem:color-red color) (lem:color-green color) (lem:color-blue color))))

(defun simple-text-p (string)
  "True when each character of STRING is a printable ASCII character: the
monospace font draws them one cell apart.  Others are drawn cell by cell."
  (every (lambda (character) (char<= #\Space character #\~)) string))

(defun paint-text (screen string column row color bold)
  "Draw STRING from the cell COLUMN of ROW in COLOR."
  (let ((font (if bold (cdr (screen-fonts screen)) (car (screen-fonts screen))))
        (baseline (+ (cell-y screen row) (screen-ascent screen))))
    (if (simple-text-p string)
        (native:native-text (* column (screen-cell-width screen)) baseline string font color)
        (loop :with cell := column
              :for character :across string
              :for width := (lem:string-width (string character))
              :do (native:native-text (* cell (screen-cell-width screen))
                                      baseline (string character) font color)
                  (incf cell width)))))

(defun paint-cell-rect (screen column row width height color)
  "Fill WIDTH x HEIGHT cells from COLUMN, ROW with COLOR, on whole px so
that the rectangles side by side leave no seam."
  (let ((x (cell-x screen column))
        (y (cell-y screen row)))
    (native:native-rect x y (- (cell-x screen (+ column width)) x)
                        (- (cell-y screen (+ row height)) y)
                        color)))

(defun paint-run (screen run x y frame)
  "Paint RUN of the row Y of a view whose left edge is the cell X."
  (let* ((column (+ x (view:run-column run)))
         (width (view:run-width run))
         (string (view:run-string run))
         (cursor-bar-p (and (view:run-cursor run)
                            (not (eq :box (frame-cursor-type frame)))))
         (background (rgb (if cursor-bar-p :background (view:run-background run)) frame))
         (foreground (rgb (if cursor-bar-p :foreground (view:run-foreground run)) frame)))
    (when (< 0 width)
      (paint-cell-rect screen column y width 1 background)
      (when (and string (< 0 (length string)))
        (paint-text screen string column y foreground (view:run-bold run)))
      (when (view:run-underline run)
        (native:native-rect (cell-x screen column)
                            (+ (cell-y screen y) (screen-ascent screen) 2)
                            (- (cell-x screen (+ column width)) (cell-x screen column))
                            1
                            (rgb (view:run-underline run) frame)))
      (when cursor-bar-p
        (let ((color (rgb (view:run-background run) frame)))
          (if (eq :bar (frame-cursor-type frame))
              (native:native-rect (cell-x screen column) (cell-y screen y)
                                  2 (screen-cell-height screen) color)
              (native:native-rect (cell-x screen column)
                                  (- (cell-y screen (1+ y)) 2)
                                  (- (cell-x screen (1+ column)) (cell-x screen column))
                                  2 color)))))))

(defun paint-border (screen snapshot frame)
  "Draw the border of a floating window half a cell outside it, over the
display's background, as the SDL frontends do."
  (let* ((half-width (floor (screen-cell-width screen) 2))
         (half-height (floor (screen-cell-height screen) 2))
         (x1 (- (cell-x screen (snapshot-x snapshot)) half-width))
         (y1 (- (cell-y screen (snapshot-y snapshot)) half-height))
         (x2 (+ (cell-x screen (+ (snapshot-x snapshot) (snapshot-width snapshot))) half-width))
         (y2 (+ (cell-y screen (+ (snapshot-y snapshot) (snapshot-height snapshot)
                                  (if (snapshot-use-modeline snapshot) 1 0)))
                half-height))
         (color (rgb (frame-border frame) frame)))
    (native:native-rect x1 y1 (- x2 x1) (- y2 y1) (rgb :background frame))
    (flet ((line (x y width height)
             (native:native-rect x y width height color)))
      (line x1 (1- y2) (- x2 x1) 1)
      (line (1- x2) y1 1 (- y2 y1))
      (line x1 y1 1 (- y2 y1))
      (unless (eq :left-border (snapshot-border-shape snapshot))
        (line x1 y1 (- x2 x1) 1)))))

(defun paint-separator (screen snapshot frame)
  "Draw the line in the column left of a window that has another on its left."
  (let* ((column (1- (snapshot-x snapshot)))
         (row (snapshot-y snapshot))
         (height (+ (snapshot-height snapshot) (if (snapshot-use-modeline snapshot) 1 0)))
         (colors (frame-separator frame)))
    (paint-cell-rect screen column row 1 height (rgb (cdr colors) frame))
    (native:native-rect (+ (cell-x screen column) (floor (screen-cell-width screen) 2) -1)
                        (cell-y screen row)
                        2
                        (- (cell-y screen (+ row height)) (cell-y screen row))
                        (rgb (car colors) frame))))

(defun paint-snapshot (screen snapshot frame)
  (let ((x (snapshot-x snapshot))
        (y (snapshot-y snapshot)))
    (when (and (eq :floating (snapshot-kind snapshot))
               (snapshot-border snapshot)
               (< 0 (snapshot-border snapshot)))
      (paint-border screen snapshot frame))
    (when (and (eq :tile (snapshot-kind snapshot)) (< 0 x))
      (paint-separator screen snapshot frame))
    (native:native-clip (cell-x screen x) (cell-y screen y)
                        (- (cell-x screen (+ x (snapshot-width snapshot))) (cell-x screen x))
                        (- (cell-y screen (+ y (snapshot-height snapshot)
                                             (if (snapshot-use-modeline snapshot) 1 0)))
                           (cell-y screen y)))
    (loop :for runs :across (snapshot-lines snapshot)
          :for row :from y
          :do (dolist (run runs)
                (paint-run screen run x row frame)))
    (when (snapshot-use-modeline snapshot)
      (dolist (run (snapshot-modeline snapshot))
        (paint-run screen run x (+ y (snapshot-height snapshot)) frame)))
    (native:native-unclip)))

(defun paint-preedit (screen frame)
  "Draw what the input method composes at the cursor, underlined."
  (let ((preedit (screen-preedit screen))
        (cursor (frame-cursor frame)))
    (when (and cursor (< 0 (length preedit)))
      (let ((width (lem:string-width preedit))
            (column (car cursor))
            (row (cdr cursor)))
        (paint-cell-rect screen column row width 1 (rgb :background frame))
        (paint-text screen preedit column row (rgb :foreground frame) nil)
        (native:native-rect (cell-x screen column)
                            (+ (cell-y screen row) (screen-ascent screen) 2)
                            (- (cell-x screen (+ column width)) (cell-x screen column))
                            1
                            (rgb :foreground frame))))))

(defmethod native:native-paint ((screen screen) width height)
  (ensure-fonts screen)
  (update-grid screen width height)
  (let ((frame (screen-frame screen)))
    (if (null frame)
        (native:native-rect 0 0 width height '(0 0 0))
        (progn
          (native:native-rect 0 0 width height (rgb :background frame))
          (dolist (snapshot (frame-snapshots frame))
            (paint-snapshot screen snapshot frame))
          (paint-preedit screen frame)))))

(defmethod native:native-caret-rect ((screen screen))
  (let* ((frame (screen-frame screen))
         (cursor (and frame (frame-cursor frame))))
    (when (and cursor (screen-fonts screen))
      (list (cell-x screen (car cursor))
            (cell-y screen (cdr cursor))
            (max 1 (- (cell-x screen (1+ (car cursor))) (cell-x screen (car cursor))))
            (screen-cell-height screen)))))

;;; Events

(defun send-key (key)
  "Give KEY to the editor; C-] interrupts what it does, as in the SDL frontends."
  (if (lem:match-key key :ctrl t :sym "]")
      (lem:send-abort-event (lem:find-editor-thread) nil)
      (lem:send-event key)))

(defun handle-key (screen name ctrl alt shift)
  (setf (screen-typed-key-character screen) nil)
  (let ((key (keyboard:key-event-to-key name ctrl alt shift)))
    (when key
      (when (= 1 (length (symbol-name name)))
        (setf (screen-typed-key-character screen) (char (symbol-name name) 0)))
      (send-key key))))

(defun handle-text (screen text)
  (let ((typed (shiftf (screen-typed-key-character screen) nil)))
    (setf (screen-preedit screen) "")
    ;; The window may give the text of a key pressed with Alt after it: that
    ;; key was sent as M-x, the x is not typed.
    (unless (and typed (= 1 (length text)) (char-equal typed (char text 0)))
      (mapc #'send-key (keyboard:text-to-keys text)))
    (native:native-invalidate (screen-element screen))))

(defun handle-text-editing (screen text)
  (setf (screen-preedit screen) text)
  (native:native-invalidate (screen-element screen)))

(defun mouse-button (button)
  (case button
    (1 :button-1)
    (2 :button-2)
    (3 :button-3)
    (4 :button-4)))

(defun handle-mouse-down (screen x y button count)
  (let ((button (mouse-button button))
        (cell (pixel-cell screen x y)))
    (when button
      (setf (screen-pressed-button screen) button
            (screen-pointer-cell screen) cell)
      ;; Lem counts in cells here (lem-if:get-char-width is 1), and so do
      ;; its "pixels".
      (lem:receive-mouse-button-down (car cell) (cdr cell) (car cell) (cdr cell) button count))))

(defun handle-mouse-up (screen x y button)
  (let ((button (mouse-button button))
        (cell (pixel-cell screen x y)))
    (setf (screen-pressed-button screen) nil)
    (when button
      (lem:receive-mouse-button-up (car cell) (cdr cell) (car cell) (cdr cell) button))))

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

(defun handle-event (screen event)
  "Handle the window's EVENT given to the element (see
clairn.native-element:native-event); true when it was taken."
  (destructuring-bind (kind &rest arguments) event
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
         (handle-mouse-down screen x y button count))
       t)
      (:mouse-up
       (destructuring-bind (x y &optional (button 1) &rest modifiers) arguments
         (declare (ignore modifiers))
         (handle-mouse-up screen x y button))
       t)
      (:mouse-move (handle-mouse-move screen (first arguments) (second arguments)) t)
      (:wheel
       (destructuring-bind (dx dy x y) arguments
         (handle-wheel screen dx dy x y))
       t)
      ((:focus :blur) t)
      (otherwise nil))))

(defmethod native:native-event ((screen screen) event)
  (handler-case (handle-event screen event)
    (error (condition)
      (log:error "lem-stele: ~A while handling ~S" condition event)
      t)))

;;; The element

(defun screen-mount (screen element)
  "Make ELEMENT, an element of the page, the native element of SCREEN.  The
window's thread, while its loop runs."
  (setf (screen-element screen) element
        ;; Clairn binds the function that wakes its loop while the window
        ;; runs; other threads need it to have what they post run at once.
        (screen-wake screen) clairn/platform/common:*wake-window*)
  (native:attach-native-element element screen))
