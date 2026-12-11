(defpackage :lem-sdl3/ui-gutter
  (:use :cl)
  (:local-nicknames (:chrome :lem-sdl3/chrome)
                    (:display :lem-sdl3/display)
                    (:git :lem-sdl3/ui-git)
                    (:theme :lem-sdl3/ui-theme)
                    (:ui-render :lem-sdl3/ui-render)
                    (:view :lem-sdl3/view))
  (:export :show-gutter
           :hide-gutter
           :gutter-shown-p
           :sdl3-toggle-gutter
           :visible-lines
           :hunk-marks)
  (:documentation "Git diff bars along the left edge of each window, after
Zed's gutter: a green bar beside lines added since Git's HEAD, a yellow one
beside lines changed, and a red wedge where lines were removed, following
the buffer as it is edited.  Lem's own gutter, its line numbers, stays
as it is."))
(in-package :lem-sdl3/ui-gutter)

(defvar *gutter* nil
  "The gutter's overlay while it is shown, or NIL.")

(defparameter *bar-width* 3
  "A diff bar's width in window coordinates (points on macOS).")

(defclass gutter (chrome:surface) ()
  (:default-initargs :side :overlay :order 40 :hit-test-p nil)
  (:documentation "The overlay the diff bars are drawn on, which the mouse
passes through."))

(defun visible-lines (window)
  "The buffer line on each row WINDOW shows, top to bottom, a list: a line
wrapped over rows is on each of them."
  (let ((rows (max 1 (lem:window-height-without-modeline window))))
    (lem:with-point ((point (lem:window-view-point window)))
      (loop :repeat rows
            :collect (lem:line-number-at-point point)
            :while (lem:move-to-next-virtual-line point 1 window)))))

(defun hunk-marks (hunks lines)
  "The marks HUNKS make beside the rows showing LINES (see visible-lines),
as a list of (KIND FIRST-ROW ROWS): a bar over ROWS rows for :ADDED and
:MODIFIED lines, and for :DELETED ones a wedge at the top of FIRST-ROW,
the row after them (ROWS 0)."
  (loop :for (kind start count) :in hunks
        :for mark := (if (eq kind :deleted)
                         (alexandria:when-let ((row (position (1+ start) lines)))
                           (list :deleted row 0))
                         (let ((rows (loop :for line :in lines
                                           :for row :from 0
                                           :when (and (<= start line) (< line (+ start count)))
                                             :collect row)))
                           (when rows
                             (list kind (first rows) (length rows)))))
        :when mark :collect mark))

(defun draw-window-marks (display colors window scale)
  (alexandria:when-let ((hunks (git:buffer-hunks (lem:window-buffer window))))
    (multiple-value-bind (x y) (view:view-pixel-rect (lem:window-view window) display)
      (let ((row-height (display:display-char-height display))
            (width (* *bar-width* scale)))
        (loop :for (kind row rows) :in (hunk-marks hunks (visible-lines window))
              :for top := (+ y (* row row-height))
              :do (if (eq kind :deleted)
                      (ui-render:fill-box display (theme:color colors :deleted)
                                          x (- top scale) (* 2 width) (* 2 scale) scale)
                      (ui-render:fill-box display (theme:color colors kind)
                                          x top width (* rows row-height) 0)))))))

(defmethod chrome:render-surface ((gutter gutter) display width height)
  (declare (ignore width height))
  (let ((scale (round (first (display:display-scale display))))
        (colors (theme:theme-colors display)))
    (dolist (window (lem:window-list))
      (draw-window-marks display colors window scale))))

(defun gutter-shown-p ()
  "True if the diff bars are shown."
  (not (null *gutter*)))

(defun show-gutter ()
  "Show Git diff bars along the left edge of each window."
  (unless *gutter*
    (setf *gutter* (make-instance 'gutter))
    (chrome:register-surface *gutter*)))

(defun hide-gutter ()
  "Hide the diff bars."
  (alexandria:when-let ((gutter *gutter*))
    (setf *gutter* nil)
    (chrome:unregister-surface gutter)))

(lem:define-command sdl3-toggle-gutter () ()
  "Show or hide the SDL3 frontend's Git diff bars."
  (if (gutter-shown-p)
      (hide-gutter)
      (show-gutter)))

(lem:add-hook lem:*after-init-hook*
              (lambda ()
                (when (and (lem:config :sdl3-gutter t) (display:current-display))
                  (show-gutter))))
