(defpackage :lem-sdl3/ui-indent-guides
  (:use :cl)
  (:local-nicknames (:chrome :lem-sdl3/chrome)
                    (:display :lem-sdl3/display)
                    (:gutter :lem-sdl3/ui-gutter)
                    (:theme :lem-sdl3/ui-theme)
                    (:ui-render :lem-sdl3/ui-render)
                    (:view :lem-sdl3/view))
  (:export :show-indent-guides
           :hide-indent-guides
           :indent-guides-shown-p
           :sdl3-toggle-indent-guides
           :guide-columns
           :guides-buffer-p)
  (:documentation "Indent guides, after Zed's: a faint vertical line at each
level of indentation, every indent-size columns (4 unless the mode sets
its own), down the lines indented past it.  A blank line takes the guides of the lines around it, so a guide
runs on through it.  They are drawn only in a buffer of code or of a file,
not in one such as the dashboard, whose text is indented to center it."))
(in-package :lem-sdl3/ui-indent-guides)

(defvar *indent-guides* nil
  "The guides' overlay while it is shown, or NIL.")

(defparameter *default-indent-size* 4
  "The columns between guides in a buffer whose mode sets no indent-size of
its own: Zed's default tab size.")

(defclass indent-guides (chrome:surface) ()
  (:default-initargs :side :overlay :order 45 :hit-test-p nil)
  (:documentation "The overlay the guides are drawn on, which the mouse
passes through."))

(defun fill-blank-rows (indents)
  "INDENTS with each NIL (a blank row) replaced by the smaller of the
indentations of the nearest rows around it that are not blank, or 0."
  (let ((indents (coerce indents 'vector)))
    (flet ((nearest (start step)
             (loop :for i := (+ start step) :then (+ i step)
                   :while (< -1 i (length indents))
                   :thereis (aref indents i))))
      (loop :for indent :across indents
            :for i :from 0
            :collect (or indent
                         (min (or (nearest i -1) 0) (or (nearest i 1) 0)))))))

(defun guide-columns (indents size &optional wrapped)
  "The columns of each row's guides, from INDENTS, each row's indentation
in columns or NIL for a blank row (see fill-blank-rows): every multiple of
SIZE before the row's indentation.  A row WRAPPED (a list of booleans, one
a row) says goes on a line wrapped from the row above, whose text starts at
the left edge, so it has none."
  (loop :for indent :in (fill-blank-rows indents)
        :for rest := wrapped :then (rest rest)
        :collect (unless (first rest)
                   (loop :for column :from 0 :below indent :by (max 1 size)
                         :collect column))))

(defun row-indents (window)
  "The indentation in columns of the line on each row WINDOW shows, or NIL
for a blank line, and as a second value whether each row goes on a line
wrapped from the row above."
  (let ((buffer (lem:window-buffer window))
        (lines (gutter:visible-lines window)))
    (lem:with-point ((point (lem:buffer-point buffer)))
      (values (loop :for line :in lines
                    :collect (progn
                               (lem:move-to-line point line)
                               (lem:line-start point)
                               (unless (lem:blank-line-p point)
                                 (lem:back-to-indentation point)
                                 (lem:point-column point))))
              (loop :for previous := nil :then line
                    :for line :in lines
                    :collect (eql line previous))))))

(defun indent-size (buffer)
  "The columns between BUFFER's guides: the indent-size its mode sets, or
*default-indent-size*."
  (or (lem:variable-value 'lem/language-mode:indent-size :buffer buffer)
      *default-indent-size*))

(defun guides-buffer-p (buffer)
  "True if BUFFER gets indent guides: its major mode is a language mode, or
it visits a file.  A buffer such as the dashboard, which pads its lines to
center them, has neither, and would get a guide in the padding."
  (or (subtypep (lem:buffer-major-mode buffer) 'lem/language-mode:language-mode)
      (not (null (lem:buffer-filename buffer)))))

(defun draw-window-guides (display color window scale)
  (multiple-value-bind (x y width) (view:view-pixel-rect (lem:window-view window) display)
    (let ((char-width (display:display-char-width display))
          (row-height (display:display-char-height display))
          (text-x (+ x (* (lem:window-left-width window)
                          (display:display-char-width display)))))
      (loop :for columns :in (multiple-value-bind (indents wrapped) (row-indents window)
                               (guide-columns indents (indent-size (lem:window-buffer window))
                                              wrapped))
            :for row :from 0
            :do (loop :for column :in columns
                      :for guide-x := (+ text-x (* column char-width))
                      :while (< guide-x (+ x width))
                      :do (ui-render:fill-box display color guide-x (+ y (* row row-height))
                                              scale row-height 0))))))

(defmethod chrome:render-surface ((guides indent-guides) display width height)
  (declare (ignore width height))
  (let ((scale (round (first (display:display-scale display))))
        (color (ui-render:translucent
                (theme:color (theme:theme-colors display) :border) 0.6)))
    (dolist (window (lem:window-list))
      (when (guides-buffer-p (lem:window-buffer window))
        (draw-window-guides display color window scale)))))

(defun indent-guides-shown-p ()
  "True if the indent guides are shown."
  (not (null *indent-guides*)))

(defun show-indent-guides ()
  "Show indent guides in each window."
  (unless *indent-guides*
    (setf *indent-guides* (make-instance 'indent-guides))
    (chrome:register-surface *indent-guides*)))

(defun hide-indent-guides ()
  "Hide the indent guides."
  (alexandria:when-let ((guides *indent-guides*))
    (setf *indent-guides* nil)
    (chrome:unregister-surface guides)))

(lem:define-command sdl3-toggle-indent-guides () ()
  "Show or hide the SDL3 frontend's indent guides."
  (if (indent-guides-shown-p)
      (hide-indent-guides)
      (show-indent-guides)))

(lem:add-hook lem:*after-init-hook*
              (lambda ()
                (when (and (lem:config :sdl3-indent-guides t) (display:current-display))
                  (show-indent-guides))))
