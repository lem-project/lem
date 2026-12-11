(defpackage :lem-sdl3/ui-toolbar
  (:use :cl)
  (:local-nicknames (:chrome :lem-sdl3/chrome)
                    (:display :lem-sdl3/display)
                    (:theme :lem-sdl3/ui-theme)
                    (:tooltip :lem-sdl3/ui-tooltip)
                    (:ui :lem-sdl3/ui-layout)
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

(defclass toolbar (tooltip:tooltip-surface) ()
  (:default-initargs :side :top :order -10)
  (:documentation "The toolbar's surface."))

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

(defmethod tooltip:element-tooltip ((toolbar toolbar) id)
  (alexandria:when-let ((item (find-item id)))
    (values (second item) (tooltip:command-keys (third item)))))

(defun toolbar-button (surface item scale colors)
  "A ghost icon button running ITEM's command."
  (theme:icon-button surface (button-id item) colors (first item) *button-size* scale
                     :on-click (lambda () (run-command (third item)))))

(defun buffer-status (scale colors)
  "The current buffer's name, with a dot if it is modified, and its mode."
  (let ((buffer (lem:current-buffer)))
    (ui:element :gap (* 8 scale) :align-y :center :padding (list 0 (* 10 scale))
                :children (list (ui:text-element (lem:buffer-name buffer)
                                                 :color (theme:color colors :text))
                                (when (lem:buffer-modified-p buffer)
                                  (ui:text-element "●" :color (theme:color colors :muted)))
                                (ui:text-element (lem:mode-name (lem:buffer-major-mode buffer))
                                                 :color (theme:color colors :muted))))))

(defun build-toolbar (surface width height scale)
  "The toolbar's elements, in the colours of the editor's theme: a row of
buttons over a one-point rule along its bottom."
  (declare (ignore width height))
  (let ((colors (theme:theme-colors (display:current-display))))
    (ui:element :direction :column :width :grow :height :grow
                :background (theme:color colors :surface)
                :children
                (list (ui:element :width :grow :height :grow :align-y :center
                                  :padding (list 0 (* 6 scale)) :gap (* 2 scale)
                                  :children (append
                                             (loop :for item :in *toolbar-items*
                                                   :collect (if (eq item :separator)
                                                                (theme:divider colors scale)
                                                                (toolbar-button surface item scale
                                                                                colors)))
                                             (list (ui:element :width :grow)
                                                   (buffer-status scale colors))))
                      (theme:hairline colors scale)))))

(defun toolbar-shown-p ()
  "True if the toolbar is shown."
  (not (null *toolbar*)))

(defun show-toolbar ()
  "Show the toolbar along the top of the window."
  (unless *toolbar*
    (setf *toolbar* (make-instance 'toolbar :size *toolbar-height* :build #'build-toolbar))
    (chrome:register-surface *toolbar*)))

(defun hide-toolbar ()
  "Hide the toolbar, giving its room back to the editor."
  (alexandria:when-let ((toolbar *toolbar*))
    (tooltip:forget-surface toolbar)
    (setf *toolbar* nil)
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
