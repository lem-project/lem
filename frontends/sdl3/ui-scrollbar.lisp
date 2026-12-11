(defpackage :lem-sdl3/ui-scrollbar
  (:use :cl)
  (:local-nicknames (:chrome :lem-sdl3/chrome)
                    (:display :lem-sdl3/display)
                    (:git :lem-sdl3/ui-git)
                    (:theme :lem-sdl3/ui-theme)
                    (:ui-render :lem-sdl3/ui-render)
                    (:view :lem-sdl3/view))
  (:export :show-scrollbars
           :hide-scrollbars
           :scrollbars-shown-p
           :sdl3-toggle-scrollbars
           :sdl3-toggle-minimap
           :thumb-extent
           :line-at
           :minimap-first-line)
  (:documentation "Scrollbars over the right edge of each window, after
Zed's: a thin translucent thumb, with marks in the track for the cursor,
the search's matches and the lines changed since Git's HEAD, and an
optional minimap beside it, a sketch of the buffer's lines with the part
the window shows highlighted.  Dragging the thumb or the minimap scrolls;
clicking the track jumps there."))
(in-package :lem-sdl3/ui-scrollbar)

(defvar *scrollbars* nil
  "The scrollbars' overlay while they are shown, or NIL.")

(defvar *minimap* nil
  "True if the minimap is shown beside each window's scrollbar.")

(defparameter *scrollbar-width* 10
  "A scrollbar's width in window coordinates (points on macOS).")

(defparameter *minimap-width* 90
  "The minimap's width in window coordinates.")

(defparameter *minimap-line-height* 2
  "The height of a line in the minimap, in window coordinates.")

(defparameter *minimap-columns* 100
  "The columns of text the minimap's width holds.")

(defclass scrollbars (chrome:surface)
  ((bars :initform '()
         :accessor scrollbars-bars
         :documentation "The last frame's bars, a list of plists with the
window and its track's, thumb's and minimap's rectangles in pixels: what the
mouse is tested against.")
   (drag :initform nil
         :accessor scrollbars-drag
         :documentation "While a thumb or minimap is dragged, (WINDOW
OFFSET): the pointer's offset in pixels from the thumb's top.")
   (hovered :initform nil
            :accessor scrollbars-hovered
            :documentation "The window whose bar the pointer is over, or
NIL."))
  (:default-initargs :side :overlay :order 50)
  (:documentation "The overlay the scrollbars are drawn on, which takes the
mouse only over them."))

;;; Geometry

(defun thumb-extent (top visible total track-height)
  "Where the thumb lies in a track TRACK-HEIGHT pixels high, as values its
offset from the track's top and its height, for a window showing VISIBLE
lines from line TOP of TOTAL.  The window can scroll until its last line is
at its top, so the range is TOTAL plus VISIBLE less one."
  (let* ((range (max 1 (+ total visible -1)))
         (height (max (min track-height 16) (* track-height (/ visible range)))))
    (values (min (- track-height height) (* (- track-height height) (/ (1- top) (max 1 (- range visible)))))
            height)))

(defun line-at (offset visible total track-height thumb-height)
  "The line a window showing VISIBLE lines of TOTAL shows at its top when
its thumb, THUMB-HEIGHT pixels high, is OFFSET pixels down its track."
  (let ((range (max 1 (+ total visible -1)))
        (free (max 1 (- track-height thumb-height))))
    (max 1 (min total (1+ (round (* (/ (max 0 (min free offset)) free) (- range visible))))))))

(defun minimap-first-line (top visible total capacity)
  "The first line the minimap shows when it holds CAPACITY lines and the
window shows VISIBLE lines from TOP of TOTAL: it scrolls along with the
window, so its top and bottom meet the buffer's together."
  (if (<= total capacity)
      1
      (1+ (round (* (- total capacity)
                    (/ (1- top) (max 1 (- total visible))))))))

(defun window-lines (window)
  "WINDOW's top line, the lines it shows, and its buffer's lines, as
values."
  (let ((buffer (lem:window-buffer window)))
    (values (lem:line-number-at-point (lem:window-view-point window))
            (max 1 (lem:window-height-without-modeline window))
            (lem:buffer-nlines buffer))))

(defun window-bar (window display scale)
  "WINDOW's bar on DISPLAY, a plist (see scrollbars-bars), or NIL if it is
too small for one."
  (multiple-value-bind (x y width height) (view:view-pixel-rect (lem:window-view window) display)
    (declare (ignore height))
    (multiple-value-bind (top visible total) (window-lines window)
      (let* ((bar-width (* *scrollbar-width* scale))
             (track-height (* visible (display:display-char-height display)))
             (track-x (- (+ x width) bar-width))
             (map-width (if *minimap* (* *minimap-width* scale) 0)))
        (when (> width (+ bar-width map-width (* 8 bar-width)))
          (multiple-value-bind (thumb-y thumb-height) (thumb-extent top visible total track-height)
            (list :window window :top top :visible visible :total total
                  :track (list track-x y bar-width track-height)
                  :thumb (list track-x (+ y thumb-y) bar-width thumb-height)
                  :minimap (when *minimap*
                             (list (- track-x map-width) y map-width track-height)))))))))

(defun inside-p (rect x y)
  (and rect
       (destructuring-bind (rx ry rw rh) rect
         (and (<= rx x) (< x (+ rx rw)) (<= ry y) (< y (+ ry rh))))))

(defun bar-at (scrollbars x y)
  "The bar whose track or minimap is under X, Y, and which, as values."
  (dolist (bar (scrollbars-bars scrollbars))
    (cond ((inside-p (getf bar :track) x y) (return (values bar :track)))
          ((inside-p (getf bar :minimap) x y) (return (values bar :minimap))))))

;;; Drawing

(defun search-lines (buffer)
  "The lines of BUFFER's search matches, as isearch highlights them."
  (let ((attributes (list (lem:ensure-attribute 'lem/isearch:isearch-highlight-attribute nil)
                          (lem:ensure-attribute 'lem/isearch:isearch-highlight-active-attribute nil))))
    (loop :for overlay :in (lem:buffer-overlays buffer)
          :when (member (lem:ensure-attribute (lem:overlay-attribute overlay) nil) attributes)
            :collect (lem:line-number-at-point (lem:overlay-start overlay)))))

(defun line-shapes (buffer)
  "Each line of BUFFER as (INDENT . LENGTH) in columns, a vector, kept
until BUFFER changes."
  (let ((tick (lem:buffer-modified-tick buffer))
        (cached (lem:buffer-value buffer 'minimap-lines)))
    (if (eql tick (car cached))
        (cdr cached)
        (let ((shapes (make-array (lem:buffer-nlines buffer) :fill-pointer 0)))
          (lem:with-point ((point (lem:buffer-start-point buffer)))
            (loop
              (let* ((line (lem:line-string point))
                     (indent (or (position-if-not (lambda (c) (member c '(#\Space #\Tab))) line)
                                 (length line))))
                (vector-push-extend (cons indent (- (length line) indent)) shapes))
              (unless (lem:line-offset point 1)
                (return))))
          (setf (lem:buffer-value buffer 'minimap-lines) (cons tick shapes))
          shapes))))

(defun mark (display color track line total height)
  "Draw a mark HEIGHT pixels high in TRACK at LINE of TOTAL."
  (destructuring-bind (x y width track-height) track
    (ui-render:fill-box display color x
                        (+ y (min (- track-height height)
                                  (floor (* track-height (/ (1- line) (max 1 total))))))
                        width height 0)))

(defun draw-hunks (display colors bar scale)
  (let ((hunks (git:buffer-hunks (lem:window-buffer (getf bar :window)))))
    (destructuring-bind (x y width track-height) (getf bar :track)
      (declare (ignore width))
      (let ((total (getf bar :total)))
        (loop :for (kind start count) :in hunks
              :do (mark display (theme:color colors kind) (list x y (* 3 scale) track-height)
                        start total
                        (max (* 2 scale) (floor (* track-height (/ (max 1 count) (max 1 total)))))))))))

(defun draw-minimap (display colors bar scale)
  (destructuring-bind (x y width height) (getf bar :minimap)
    (let* ((buffer (lem:window-buffer (getf bar :window)))
           (shapes (line-shapes buffer))
           (line-height (* *minimap-line-height* scale))
           (capacity (max 1 (floor height line-height)))
           (first (minimap-first-line (getf bar :top) (getf bar :visible) (getf bar :total) capacity))
           (column (/ width *minimap-columns*))
           (ink (ui-render:translucent (theme:color colors :text) 0.35)))
      (ui-render:fill-box display (ui-render:translucent (theme:color colors :editor) 0.92)
                          x y width height 0)
      (ui-render:fill-box display (theme:color colors :border) x y scale height 0)
      (loop :for line :from first :below (min (1+ (length shapes)) (+ first capacity))
            :for row :from 0
            :for (indent . length) := (aref shapes (1- line))
            :when (plusp length)
              :do (ui-render:fill-box display ink
                                      (+ x (* 4 scale) (* column (min indent *minimap-columns*)))
                                      (+ y (* row line-height))
                                      (max 1 (* column (min length (- *minimap-columns* indent))))
                                      (max 1 (- line-height (floor scale 2)))
                                      0))
      (ui-render:fill-box display
                          (ui-render:translucent (theme:color colors :text)
                                                 (if (eq (scrollbars-hovered *scrollbars*)
                                                         (getf bar :window))
                                                     0.14 0.08))
                          x (+ y (* line-height (- (getf bar :top) first)))
                          width (* line-height (getf bar :visible)) 0))))

(defun draw-bar (display colors bar scale)
  (let* ((window (getf bar :window))
         (active (or (eq window (scrollbars-hovered *scrollbars*))
                     (eq window (first (scrollbars-drag *scrollbars*)))))
         (buffer (lem:window-buffer window))
         (track (getf bar :track)))
    (when (getf bar :minimap)
      (draw-minimap display colors bar scale))
    (when active
      (destructuring-bind (x y width height) track
        (ui-render:fill-box display (ui-render:translucent (theme:color colors :text) 0.06)
                            x y width height 0)))
    (when (> (+ (getf bar :total) (getf bar :visible) -1) (getf bar :visible))
      (destructuring-bind (x y width height) (getf bar :thumb)
        (ui-render:fill-box display
                            (ui-render:translucent (theme:color colors :text) (if active 0.35 0.2))
                            (+ x (* 2 scale)) y (- width (* 3 scale)) height (* 3 scale))))
    (draw-hunks display colors bar scale)
    (dolist (line (search-lines buffer))
      (mark display (theme:color colors :modified)
            (destructuring-bind (x y width height) track
              (list (+ x (floor width 2)) y (- width (floor width 2)) height))
            line (getf bar :total) (* 2 scale)))
    (when (eq window (lem:current-window))
      (mark display (ui-render:translucent (theme:color colors :text) 0.7) track
            (lem:line-number-at-point (lem:buffer-point buffer)) (getf bar :total) scale))))

(defmethod chrome:render-surface ((scrollbars scrollbars) display width height)
  (declare (ignore width height))
  (let ((scale (round (first (display:display-scale display))))
        (colors (theme:theme-colors display)))
    (setf (scrollbars-bars scrollbars)
          (loop :for window :in (lem:window-list)
                :for bar := (window-bar window display scale)
                :when bar :collect bar))
    (dolist (bar (scrollbars-bars scrollbars))
      (draw-bar display colors bar scale))))

;;; The mouse

(defmethod chrome:surface-hit-p ((scrollbars scrollbars) x y)
  (or (scrollbars-drag scrollbars)
      (not (null (bar-at scrollbars x y)))))

(defun scroll-to (window line)
  "Scroll WINDOW to show LINE at its top."
  (let ((delta (- line (lem:line-number-at-point (lem:window-view-point window)))))
    (cond ((plusp delta) (lem:scroll-down delta window))
          ((minusp delta) (lem:scroll-up (- delta) window)))))

(defun drag-to (bar offset y)
  "Scroll BAR's window for the pointer at Y dragging its thumb, or the
minimap, which maps the buffer onto its height the same way, OFFSET pixels
below where it grabbed it."
  (destructuring-bind (track-x track-y track-width track-height) (getf bar :track)
    (declare (ignore track-x track-width))
    (scroll-to (getf bar :window)
               (line-at (- y track-y offset) (getf bar :visible) (getf bar :total)
                        track-height (fourth (getf bar :thumb))))))

(defmethod chrome:surface-mouse-event ((scrollbars scrollbars) kind x y button)
  ;; :leave has no position: the pointer is over no bar.
  (multiple-value-bind (bar what) (and x y (bar-at scrollbars x y))
    (let ((before (scrollbars-hovered scrollbars)))
      (setf (scrollbars-hovered scrollbars) (and bar (getf bar :window)))
      (case kind
        (:down
         (when (and bar (eq button :button-1))
           (destructuring-bind (thumb-x thumb-y thumb-width thumb-height) (getf bar :thumb)
             (declare (ignore thumb-x thumb-width))
             (let ((offset (if (and (eq what :track) (<= thumb-y y (+ thumb-y thumb-height)))
                               (- y thumb-y)
                               ;; Off the thumb: jump so it is centred on the pointer.
                               (/ thumb-height 2))))
               (setf (scrollbars-drag scrollbars) (list (getf bar :window) offset))
               (drag-to bar offset y)))))
        (:motion
         (alexandria:when-let* ((drag (scrollbars-drag scrollbars))
                                (dragged (find (first drag) (scrollbars-bars scrollbars)
                                               :key (lambda (bar) (getf bar :window)))))
           (drag-to dragged (second drag) y)))
        (:up (setf (scrollbars-drag scrollbars) nil))
        (:wheel
         (when bar
           (lem:scroll-up (* 3 button) (getf bar :window))))
        (:leave (setf (scrollbars-hovered scrollbars) nil)))
      (unless (and (eq before (scrollbars-hovered scrollbars)) (member kind '(:leave :wheel)))
        (lem:redraw-display)))))

;;; Showing them

(defun scrollbars-shown-p ()
  "True if the scrollbars are shown."
  (not (null *scrollbars*)))

(defun show-scrollbars ()
  "Show a scrollbar over the right edge of each window."
  (unless *scrollbars*
    (setf *scrollbars* (make-instance 'scrollbars))
    (chrome:register-surface *scrollbars*)))

(defun hide-scrollbars ()
  "Hide the scrollbars and the minimap."
  (alexandria:when-let ((scrollbars *scrollbars*))
    (setf *scrollbars* nil)
    (chrome:unregister-surface scrollbars)))

(lem:define-command sdl3-toggle-scrollbars () ()
  "Show or hide the SDL3 frontend's scrollbars."
  (if (scrollbars-shown-p)
      (hide-scrollbars)
      (show-scrollbars)))

(lem:define-command sdl3-toggle-minimap () ()
  "Show or hide a minimap beside each window's scrollbar, showing the
scrollbars too."
  (setf *minimap* (not *minimap*))
  (when *minimap*
    (show-scrollbars))
  (lem:redraw-display))

(lem:add-hook lem:*after-init-hook*
              (lambda ()
                (when (display:current-display)
                  (when (lem:config :sdl3-minimap t)
                    (setf *minimap* t))
                  (when (or (lem:config :sdl3-scrollbars t) *minimap*)
                    (show-scrollbars)))))
