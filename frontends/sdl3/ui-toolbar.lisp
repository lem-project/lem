(defpackage :lem-sdl3/ui-toolbar
  (:use :cl)
  (:local-nicknames (:chrome :lem-sdl3/chrome)
                    (:display :lem-sdl3/display)
                    (:ui :lem-sdl3/ui-layout)
                    (:ui-render :lem-sdl3/ui-render)
                    (:ui-surface :lem-sdl3/ui-surface))
  (:export :*toolbar-items*
           :show-toolbar
           :hide-toolbar
           :toolbar-shown-p
           :sdl3-toggle-toolbar)
  (:documentation "A toolbar along the top of the SDL3 window, styled after
Zed's: icon buttons with no frame until the pointer is over them, a tooltip
with the command's name and key after a moment's hover, and the current
buffer's name and mode at the right.  Its colours follow the editor's
theme."))
(in-package :lem-sdl3/ui-toolbar)

(defvar *toolbar-items*
  '((#xf07c "Open" lem:find-file)
    (#xf0c7 "Save" lem:save-current-buffer)
    :separator
    (#xf0e2 "Undo" lem:undo)
    (#xf01e "Redo" lem:redo)
    :separator
    (#xf002 "Search" lem/isearch:isearch-forward)
    (#xf0db "Split" lem:split-active-window-horizontally))
  "The toolbar's buttons, left to right: each (ICON LABEL COMMAND), ICON
being a Font Awesome code point and LABEL its tooltip, or :SEPARATOR for a
divider.  Set it in your init file; the toolbar reads it every frame.")

(defvar *toolbar* nil
  "The toolbar's surface while it is shown, or NIL.")

(defparameter *toolbar-height* 32
  "The toolbar's height in window coordinates (points on macOS).")

(defparameter *button-size* 24
  "The side of a toolbar button's square, in window coordinates.")

(defparameter *tooltip-delay* 500
  "Milliseconds the pointer rests on a button before its tooltip shows.")

(defclass toolbar (ui-surface:ui-surface)
  ((tooltip :initform nil
            :accessor toolbar-tooltip
            :documentation "The tooltip shown, as (ID TEXT KEYS), or NIL.")
   (pending :initform nil
            :accessor toolbar-pending
            :documentation "The id of the button whose tooltip the timer
will show, or NIL.")
   (timer :initform nil
          :accessor toolbar-timer)
   (tooltip-surface :initform nil
                    :accessor toolbar-tooltip-surface
                    :documentation "The overlay the tooltip is drawn on,
below the toolbar, which the mouse passes through."))
  (:default-initargs :side :top)
  (:documentation "The toolbar's surface: a ui-surface with tooltips."))

(defun mix (from to amount)
  "The lem color AMOUNT (0 to 1) of the way from FROM to TO."
  (flet ((channel (reader)
           (round (+ (funcall reader from)
                     (* amount (- (funcall reader to) (funcall reader from)))))))
    (lem:make-color (channel #'lem:color-red)
                    (channel #'lem:color-green)
                    (channel #'lem:color-blue))))

(defun theme-colors (display)
  "The toolbar's colours, as a plist, from DISPLAY's background and
foreground, the way Zed's theme derives its surfaces and ghost buttons."
  (let ((background (display:display-background-color display))
        (foreground (display:display-foreground-color display)))
    (flet ((tint (amount) (mix background foreground amount)))
      (list :surface (tint 0.04)
            :border (tint 0.15)
            :hover (tint 0.10)
            :active (tint 0.16)
            :text foreground
            :muted (tint 0.62)
            :faint (tint 0.42)))))

(defun run-command (command)
  "Run COMMAND as the toolbar's button does: on the editor thread, as a
dropped file is opened."
  (lem:call-command command nil)
  (lem:redraw-display))

(defun button-id (item)
  (list :toolbar (second item)))

(defun find-item (id)
  "The item of *toolbar-items* whose button is ID, or NIL."
  (find id (remove :separator *toolbar-items*) :key #'button-id :test #'equal))

(defun toolbar-button (surface item scale colors)
  "A ghost icon button: no frame until hovered or pressed."
  (destructuring-bind (icon label command) item
    (declare (ignore label))
    (let* ((id (button-id item))
           (hovered (ui-surface:hovered-p surface id))
           (pressed (ui-surface:pressed-p surface id)))
      (ui:element :id id
                  :width (* *button-size* scale) :height (* *button-size* scale)
                  :radius (* 6 scale) :align-x :center :align-y :center
                  :background (cond (pressed (getf colors :active))
                                    (hovered (getf colors :hover)))
                  :on-click (lambda () (run-command command))
                  :children (list (ui:text-element (string (code-char icon))
                                                   :font :icon
                                                   :color (getf colors (if hovered :text :muted))))))))

(defun divider (scale colors)
  "A short vertical rule between groups of buttons."
  (ui:element :padding (list 0 (* 5 scale))
              :children (list (ui:element :width scale :height (* 14 scale)
                                          :background (getf colors :border)))))

(defun buffer-status (scale colors)
  "The current buffer's name, with a dot if it is modified, and its mode."
  (let ((buffer (lem:current-buffer)))
    (ui:element :gap (* 8 scale) :align-y :center :padding (list 0 (* 10 scale))
                :children (list (ui:text-element (lem:buffer-name buffer)
                                                 :color (getf colors :text))
                                (when (lem:buffer-modified-p buffer)
                                  (ui:text-element "●" :color (getf colors :muted)))
                                (ui:text-element (lem:mode-name (lem:buffer-major-mode buffer))
                                                 :color (getf colors :muted))))))

(defun build-toolbar (surface width height scale)
  "The toolbar's elements, in the colours of the editor's theme: a row of
buttons over a one-pixel rule along its bottom."
  (declare (ignore width height))
  (let ((colors (theme-colors (display:current-display))))
    (ui:element :direction :column :width :grow :height :grow
                :background (getf colors :surface)
                :children
                (list (ui:element :width :grow :height :grow :align-y :center
                                  :padding (list 0 (* 6 scale)) :gap (* 2 scale)
                                  :children (append
                                             (loop :for item :in *toolbar-items*
                                                   :collect (if (eq item :separator)
                                                                (divider scale colors)
                                                                (toolbar-button surface item scale
                                                                                colors)))
                                             (list (ui:element :width :grow)
                                                   (buffer-status scale colors))))
                      (ui:element :width :grow :height scale
                                  :background (getf colors :border))))))

;;; Tooltips

(defun command-keys (command)
  "The first key sequence bound to COMMAND in the global keymap, as text, or
NIL."
  (alexandria:when-let ((keyseq (first (lem:collect-command-keybindings
                                        command lem:*global-keymap*))))
    (lem:keyseq-to-string keyseq)))

(defun show-tooltip (toolbar id)
  "Show the tooltip of TOOLBAR's button ID, if the pointer is still on it."
  (setf (toolbar-pending toolbar) nil)
  (alexandria:when-let ((item (and (equal id (ui-surface:ui-surface-hovered toolbar))
                                   (find-item id))))
    (setf (toolbar-tooltip toolbar) (list id (second item) (command-keys (third item))))
    (lem:send-event #'lem:redraw-display)))

(defun cancel-tooltip (toolbar)
  "Hide TOOLBAR's tooltip and forget the one pending."
  (alexandria:when-let ((timer (toolbar-timer toolbar)))
    (lem:stop-timer timer)
    (setf (toolbar-timer toolbar) nil))
  (setf (toolbar-pending toolbar) nil)
  (when (toolbar-tooltip toolbar)
    (setf (toolbar-tooltip toolbar) nil)
    (lem:send-event #'lem:redraw-display)))

(defun schedule-tooltip (toolbar id)
  "Show the tooltip of TOOLBAR's button ID after *tooltip-delay*: at once if
another button's tooltip is up, as in Zed, so it follows the pointer along
the row."
  (let ((showing (toolbar-tooltip toolbar)))
    (cancel-tooltip toolbar)
    (setf (toolbar-pending toolbar) id)
    (if (or showing (zerop *tooltip-delay*))
        (show-tooltip toolbar id)
        (setf (toolbar-timer toolbar)
              (lem:start-timer (lem:make-timer (lambda () (show-tooltip toolbar id))
                                               :name "toolbar tooltip")
                               *tooltip-delay*)))))

(defmethod chrome:surface-mouse-event :after ((toolbar toolbar) kind x y button)
  (declare (ignore x y button))
  (let ((id (ui-surface:ui-surface-hovered toolbar)))
    (cond ((eq kind :down)
           ;; A press hides the tooltip until the pointer moves on.
           (cancel-tooltip toolbar)
           (setf (toolbar-pending toolbar) id))
          ((or (member kind '(:leave :wheel))
               (ui-surface:ui-surface-pressed toolbar)
               (null (find-item id)))
           (cancel-tooltip toolbar))
          ((or (equal id (toolbar-pending toolbar))
               (equal id (first (toolbar-tooltip toolbar)))))
          (t (schedule-tooltip toolbar id)))))

(defun build-tooltip (toolbar width height scale)
  "The tooltip overlay's elements: TOOLBAR's tooltip, if one is up, under
its button, kept inside the window WIDTH pixels wide."
  (declare (ignore height))
  (let* ((display (display:current-display))
         (tooltip (toolbar-tooltip toolbar))
         (root (ui-surface:ui-surface-root toolbar))
         (button (and tooltip root
                      (find (first tooltip) (ui:elements-in-draw-order root)
                            :key #'ui:element-id :test #'equal))))
    (ui:element
     :width :grow :height :grow
     :children
     (when button
       (destructuring-bind (id label keys) tooltip
         (declare (ignore id))
         (let* ((colors (theme-colors display))
                (measure (ui-render:display-measure-function display))
                (padding-x (* 8 scale))
                (gap (* 8 scale))
                (tooltip-width (+ (* 2 padding-x) (* 2 scale)
                                  (funcall measure label :ui)
                                  (if keys (+ gap (funcall measure keys :ui)) 0))))
           (multiple-value-bind (origin-x origin-y) (chrome:surface-origin toolbar display)
             (let ((x (+ origin-x (ui:element-x button)
                         (/ (- (ui:element-width button) tooltip-width) 2)))
                   (y (+ origin-y (ui:element-y button) (ui:element-height button)
                         (* 6 scale))))
               (list (ui:element
                      :floating (list :attach :top-left
                                      :offset-x (round (alexandria:clamp
                                                        x (* 4 scale)
                                                        (max (* 4 scale)
                                                             (- width tooltip-width (* 4 scale)))))
                                      :offset-y (round y))
                      :padding (list (* 4 scale) padding-x) :gap gap :align-y :center
                      :background (getf colors :surface)
                      :border-color (getf colors :border) :border-width scale
                      :radius (* 6 scale)
                      :children (list (ui:text-element label :color (getf colors :text))
                                      (when keys
                                        (ui:text-element keys :color (getf colors :faint))))))))))))))

;;; Showing it

(defun toolbar-shown-p ()
  "True if the toolbar is shown."
  (not (null *toolbar*)))

(defun show-toolbar ()
  "Show the toolbar along the top of the window."
  (unless *toolbar*
    (let ((toolbar (make-instance 'toolbar :size *toolbar-height* :build #'build-toolbar)))
      (setf (toolbar-tooltip-surface toolbar)
            (make-instance 'ui-surface:ui-surface
                           :side :overlay :hit-test-p nil
                           :build (lambda (surface width height scale)
                                    (declare (ignore surface))
                                    (build-tooltip toolbar width height scale))))
      (setf *toolbar* toolbar)
      (chrome:register-surface toolbar)
      (chrome:register-surface (toolbar-tooltip-surface toolbar)))))

(defun hide-toolbar ()
  "Hide the toolbar, giving its room back to the editor."
  (alexandria:when-let ((toolbar *toolbar*))
    (cancel-tooltip toolbar)
    (setf *toolbar* nil)
    (chrome:unregister-surface (toolbar-tooltip-surface toolbar))
    (chrome:unregister-surface toolbar)))

(lem:define-command sdl3-toggle-toolbar () ()
  "Show or hide the SDL3 frontend's toolbar."
  (if (toolbar-shown-p)
      (hide-toolbar)
      (show-toolbar)))

(lem:add-hook lem:*after-init-hook*
              (lambda ()
                (when (and (lem:config :sdl3-toolbar) (display:current-display))
                  (show-toolbar))))
