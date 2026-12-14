(uiop:define-package :lem-ncurses/view
  (:use :cl
        :lem-ncurses/style)
  (:export :make-view
           :view
           :view-border
           :view-scrwin
           :view-modeline-scrwin
           :ensure-window-background
           :view-x
           :view-y
           :view-width
           :view-height
           :delete-view
           :clear
           :set-view-size
           :set-view-pos
           :redraw-view-after
           :redraw-display-after
           :render-line
           :render-line-on-modeline
           :clear-to-end-of-window
           :update-display
           :set-last-print-cursor))
(in-package :lem-ncurses/view)

(deftype view-type ()
  '(member :tile :floating :header))

(defclass view ()
  ((type :initarg :type :reader view-type :type view-type)
   (border :initarg :border :reader view-border)
   (scrwin :initarg :scrwin :reader view-scrwin)
   (modeline-scrwin :initarg :modeline-scrwin :reader view-modeline-scrwin)
   (x :initarg :x :accessor view-x)
   (y :initarg :y :accessor view-y)
   (width :initarg :width :accessor view-width)
   (height :initarg :height :accessor view-height)
   (last-print-cursor-x :initform 0 :accessor view-last-print-cursor-x)
   (last-print-cursor-y :initform 0 :accessor view-last-print-cursor-y)
   ;; Generation of the window background last applied to SCRWIN (see
   ;; ensure-window-background). -1 = none applied yet: a fresh window's
   ;; cells carry pair 0, so its first fill syncs the background. In
   ;; non-direct mode the synced pair is 0 — identical to newwin's
   ;; default — so the sync is a no-op there.
   (background-generation :initform -1 :accessor view-background-generation)
   (cursor-invisible-p :initarg :cursor-invisible :reader view-cursor-invisible-p)))

(defun set-last-print-cursor (view x y)
  (setf (view-last-print-cursor-x view) x
        (view-last-print-cursor-y view) y))

(defun ensure-window-background (view)
  "Keep VIEW's window background in sync with the theme (see
lem-ncurses/term:window-background): cleared regions
(wclrtoeol/wclrtobot) fill with the pair it hands out — the theme
background pair in direct-color mode (where pair 0 is pinned to the
terminal default), pair 0 otherwise (a no-op against newwin's default
in non-direct mode, but it keeps the protocol mode-uniform, so a
hypothetical direct->non-direct re-init would reset stale direct-mode
backgrounds too). Views notice changes via the generation counter
because the frontend keeps no registry of live windows; new windows
start at generation -1, so their first fill picks the current theme
up."
  (multiple-value-bind (generation pair)
      (lem-ncurses/term:window-background)
    (when (/= (view-background-generation view) generation)
      (lem-ncurses/term:set-window-background
       (view-scrwin view) charms/ll:a_normal pair)
      (setf (view-background-generation view) generation))))

(deftype border-shape ()
  '(member nil :drop-curtain :left-border))

(defstruct border
  win
  width
  height
  size
  (shape nil :type border-shape))

(defun compute-border-window-position (x y border-size border-shape)
  (case border-shape
    (:left-border
     (list (- x border-size) y))
    (otherwise
     (let ((x (- x border-size))
           (y (- y border-size)))
       (list x y)))))

(defun compute-border-window-size (width height border-size border-shape)
  (case border-shape
    (:left-border
     (list 1 height))
    (otherwise
     (let ((width (+ width (* border-size 2)))
           (height (+ height (* border-size 2))))
       (list width height)))))

(defun make-view (x y width height &key modeline type border border-shape cursor-invisible)
  (check-type type view-type)
  (check-type border (or null integer))
  (check-type border-shape border-shape)
  (flet ((newwin (nlines ncols begin-y begin-x)
           (let ((win (charms/ll:newwin nlines ncols begin-y begin-x)))
             (when modeline (charms/ll:keypad win 1))
             win)))
    (make-instance 'view
                   :type type
                   :border (when (and border (< 0 border))
                             (destructuring-bind (x y)
                                 (compute-border-window-position x y border border-shape)
                               (destructuring-bind (width height)
                                   (compute-border-window-size width height border border-shape)
                                 (let ((win (newwin height width y x)))
                                   (make-border :win win
                                                :width width
                                                :height height
                                                :size border
                                                :shape border-shape)))))
                   :scrwin (newwin height width y x)
                   ;; The modeline window deliberately gets no
                   ;; set-window-background: render-line-on-modeline
                   ;; paints it with an explicit full-width
                   ;; print-string every frame, and nothing ever
                   ;; wclrtoeol's it (unlike scrwin, whose cleared
                   ;; regions need the theme background pair).
                   :modeline-scrwin (when modeline (newwin 1 width (+ y height) x))
                   :x x
                   :y y
                   :width width
                   :height height
                   :cursor-invisible cursor-invisible)))

(defun delete-view (view)
  "Destroy the view's main and modeline windows, ignoring curses errors."
  ;; XXX: Muffle "Unhandled memory fault at ..." error
  (ignore-errors (charms/ll:delwin (view-scrwin view)))
  (when (view-modeline-scrwin view)
    (charms/ll:delwin (view-modeline-scrwin view))))

(defun clear (view)
  (charms/ll:clearok (view-scrwin view) 1)
  (when (view-modeline-scrwin view)
    (charms/ll:clearok (view-modeline-scrwin view) 1)))

(defun set-view-size (view width height)
  (setf (view-width view) width)
  (setf (view-height view) height)
  (charms/ll:wresize (view-scrwin view) height width)
  (alexandria:when-let (border (view-border view))
    (destructuring-bind (b-width b-height)
        (compute-border-window-size width height (border-size border) (border-shape border))
      (setf (border-width border) b-width
            (border-height border) b-height)
      (charms/ll:wresize (border-win border) b-height b-width)))
  (when (view-modeline-scrwin view)
    (charms/ll:mvwin (view-modeline-scrwin view)
                     (+ (view-y view) height)
                     (view-x view))
    (charms/ll:wresize (view-modeline-scrwin view)
                       1
                       width)))

(defun set-view-pos (view x y)
  (setf (view-x view) x)
  (setf (view-y view) y)
  (charms/ll:mvwin (view-scrwin view) y x)
  (alexandria:when-let (border (view-border view))
    (destructuring-bind (b-x b-y)
        (compute-border-window-position x y (border-size border) (border-shape border))
      (cond ((eq :left-border (border-shape (view-border view)))
             (charms/ll:mvwin (border-win border) b-y b-x))
            (t
             (charms/ll:mvwin (border-win border) b-y b-x)))))
  (when (view-modeline-scrwin view)
    (charms/ll:mvwin (view-modeline-scrwin view)
                     (+ y (view-height view))
                     x)))

(defun draw-border (border)
  (let ((win (border-win border))
        (h (1- (border-height border)))
        (w (1- (border-width border))))
    (multiple-value-bind (attrs pair)
        (lem-ncurses/attribute:attribute-to-attr-and-pair (border-attribute))
      ;; wattr_set applies pair + attrs in one call (see print-string)
      ;; and the closing call resets both.
      (lem-ncurses/attribute:%wattr-set win attrs pair (cffi:null-pointer))
      (labels ((border-char-at (y x char)
               (charms/ll:mvwaddstr win y x char))
             (border-row (y)
               (loop :for x :from 1 :below w
                     :do (border-char-at y x (border-horizontal))))
             (border-column (x)
               (loop :for y :from 1 :below h
                     :do (border-char-at y x (border-vertical))))
             (drop-curtain ()
               (border-char-at 0 0 (border-vertical-and-right))
               (border-char-at 0 w (border-vertical-and-left))
               (border-char-at h 0 (border-up-and-right))
               (border-char-at h w (border-up-and-left))
               (border-row 0)
               (border-row (1- (border-height border)))
               (border-column 0)
               (border-column w))
             (left-border ()
               (loop :for y :from 0 :to h
                     :do (border-char-at y 0 (border-vertical))))
             (normal ()
               (border-char-at 0 0 (border-down-and-right))
               (border-char-at 0 w (border-down-and-left))
               (border-char-at h 0 (border-up-and-right))
               (border-char-at h w (border-up-and-left))
               (border-row 0)
               (border-row (1- (border-height border)))
               (border-column 0)
               (border-column w)))
        (case (border-shape border)
          (:drop-curtain (drop-curtain))
          (:left-border (left-border))
          (otherwise (normal))))
      (lem-ncurses/attribute:%wattr-set
       win charms/ll:a_normal 0 (cffi:null-pointer)))
    (charms/ll:wnoutrefresh win)))

(defvar *display-cache* (make-hash-table :test 'equal))
(defvar *cross-positions* '())

(defun print-yx (y x str)
  (when (gethash (cons x y) *display-cache*)
    (push (cons x y) *cross-positions*))
  (setf (gethash (cons x y) *display-cache*) str)
  (charms/ll:mvaddstr y x str))

(defun get-string-at-position (x y)
  (gethash (cons x y) *display-cache*))

(defun redraw-view-after (view)
  (alexandria:when-let (border (view-border view))
    (draw-border border))
  (multiple-value-bind (attrs pair)
      (lem-ncurses/attribute:attribute-to-attr-and-pair 'modeline-inactive)
    ;; wattr_set: pair + attrs in one call; the closing call resets
    ;; stdscr to the default pair with no attributes.
    (lem-ncurses/attribute:%wattr-set
     charms/ll:*stdscr* attrs pair (cffi:null-pointer))
    (when (and (eq :tile (view-type view))
               (< 0 (view-x view)))
      (charms/ll:move (view-y view) (1- (view-x view)))
      (loop :for y :from -1 :to (view-height view)
            :do (let ((y (+ (view-y view) y)))
                  (when (<= 0 y)
                    (print-yx
                     y
                     (1- (view-x view))
                     (border-vertical))))))
    (when (and (eq :tile (view-type view))
               (< (+ (view-y view) (view-height view))
                  (lem:display-height))
               (null (view-modeline-scrwin view)))
      (loop :for x :from -1 :to (view-width view)
            :do (print-yx (+ (view-y view) (view-height view))
                          (+ (view-x view) x)
                          (border-horizontal))))
    (lem-ncurses/attribute:%wattr-set
     charms/ll:*stdscr* charms/ll:a_normal 0 (cffi:null-pointer))
    (charms/ll:wnoutrefresh charms/ll:*stdscr*))
  (when (view-modeline-scrwin view)
    (charms/ll:wnoutrefresh (view-modeline-scrwin view)))
  (charms/ll:wnoutrefresh (view-scrwin view)))

(defun redraw-display-after ()
  (loop :for (x . y) :in *cross-positions*
        :do (alexandria:when-let (str (get-string-at-position x y))
              (let ((up (get-string-at-position x (1- y)))
                    (left (get-string-at-position (1- x) y))
                    (right (get-string-at-position (1+ x) y))
                    (down (get-string-at-position x (1+ y))))
                (cond ((and (equal up (border-vertical))
                            (equal down (border-vertical))
                            (equal left (border-horizontal))
                            (null right))
                       (charms/ll:mvaddstr y x (border-vertical-and-left)))
                      ((and (equal up (border-vertical))
                            (equal down (border-vertical))
                            (equal left (border-horizontal))
                            (equal right (border-horizontal)))
                       (charms/ll:mvaddstr y x (border-vertical-and-horizontal)))
                      ((and (equal up (border-vertical))
                            (equal down (border-vertical))
                            (null left)
                            (or (equal right (border-horizontal))
                                (equal right (border-horizontal))))
                       (charms/ll:mvaddstr y x (border-vertical-and-right)))
                      ((and (equal up (border-vertical))
                            (null down)
                            (equal left (border-horizontal))
                            (equal right (border-horizontal)))
                       (charms/ll:mvaddstr y x (border-up-and-horizontal)))
                      ((and (null up)
                            (equal down (border-vertical))
                            (or (equal left (border-horizontal))
                                (equal left (border-horizontal)))
                            (or (equal right (border-horizontal))
                                (equal right (border-horizontal))))
                       (charms/ll:mvaddstr y x (border-down-and-horizontal)))))))
  (charms/ll:wnoutrefresh charms/ll:*stdscr*))

(defun update-display (current-view)
  (redraw-display-after)
  (let ((cursor-x (view-last-print-cursor-x current-view))
        (cursor-y (view-last-print-cursor-y current-view))
        (scrwin (view-scrwin current-view)))
    (cond ((view-cursor-invisible-p current-view)
           (charms/ll:curs-set 0))
          (t
           (charms/ll:curs-set 1)
           (charms/ll:wmove scrwin cursor-y cursor-x)))
    (charms/ll:wnoutrefresh scrwin)
    (charms/ll:doupdate)
    (setf *cross-positions* nil)
    (clrhash *display-cache*)))
