(defpackage :lem-sdl3/ui-toolbar
  (:use :cl)
  (:local-nicknames (:chrome :lem-sdl3/chrome)
                    (:display :lem-sdl3/display)
                    (:ui :lem-sdl3/ui-layout)
                    (:ui-surface :lem-sdl3/ui-surface))
  (:export :*toolbar-items*
           :show-toolbar
           :hide-toolbar
           :toolbar-shown-p
           :sdl3-toggle-toolbar)
  (:documentation "A toolbar along the top of the SDL3 window: buttons
with an icon and a label that run Lem commands, and the current buffer's
name and mode at the right.  Its colours follow the editor's theme."))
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
being a Font Awesome code point, or :SEPARATOR for a gap.  Set it in your
init file; the toolbar reads it every frame.")

(defvar *toolbar* nil
  "The toolbar's surface while it is shown, or NIL.")

(defparameter *toolbar-height* 30
  "The toolbar's height in window coordinates (points on macOS).")

(defun mix (from to amount)
  "The lem color AMOUNT (0 to 1) of the way from FROM to TO."
  (flet ((channel (reader)
           (round (+ (funcall reader from)
                     (* amount (- (funcall reader to) (funcall reader from)))))))
    (lem:make-color (channel #'lem:color-red)
                    (channel #'lem:color-green)
                    (channel #'lem:color-blue))))

(defun run-command (command)
  "Run COMMAND as the toolbar's button does: on the editor thread, as a
dropped file is opened."
  (lem:call-command command nil)
  (lem:redraw-display))

(defun toolbar-button (surface item scale background foreground)
  (destructuring-bind (icon label command) item
    (let ((id (list :toolbar label)))
      (ui:element :id id :padding (list (* 3 scale) (* 8 scale)) :gap (* 5 scale)
                  :radius (* 5 scale) :align-y :center
                  :background (cond ((ui-surface:pressed-p surface id)
                                     (mix background foreground 0.25))
                                    ((ui-surface:hovered-p surface id)
                                     (mix background foreground 0.14)))
                  :on-click (lambda () (run-command command))
                  :children (list (ui:text-element (string (code-char icon))
                                                   :font :icon :color foreground)
                                  (ui:text-element label :color foreground))))))

(defun buffer-status ()
  "The current buffer's name, with a dot if it is modified, and its mode."
  (let ((buffer (lem:current-buffer)))
    (format nil "~A~:[~; ●~]   ~A"
            (lem:buffer-name buffer)
            (lem:buffer-modified-p buffer)
            (lem:mode-name (lem:buffer-major-mode buffer)))))

(defun build-toolbar (surface width height scale)
  "The toolbar's elements, in the colours of the editor's theme."
  (declare (ignore width height))
  (let* ((display (display:current-display))
         (editor-background (display:display-background-color display))
         (foreground (display:display-foreground-color display))
         (background (mix editor-background foreground 0.07)))
    (ui:element :width :grow :height :grow :background background :align-y :center
                :padding (list 0 (* 6 scale)) :gap (* 2 scale)
                :children (append
                           (loop :for item :in *toolbar-items*
                                 :collect (if (eq item :separator)
                                              (ui:element :width (* 10 scale))
                                              (toolbar-button surface item scale
                                                              background foreground)))
                           (list (ui:element :width :grow)
                                 (ui:text-element (buffer-status)
                                                  :color (mix background foreground 0.6)
                                                  :padding (list 0 (* 6 scale))))))))

(defun toolbar-shown-p ()
  "True if the toolbar is shown."
  (not (null *toolbar*)))

(defun show-toolbar ()
  "Show the toolbar along the top of the window."
  (unless *toolbar*
    (setf *toolbar* (make-instance 'ui-surface:ui-surface
                                   :side :top
                                   :size *toolbar-height*
                                   :build #'build-toolbar))
    (chrome:register-surface *toolbar*)))

(defun hide-toolbar ()
  "Hide the toolbar, giving its room back to the editor."
  (when *toolbar*
    (chrome:unregister-surface *toolbar*)
    (setf *toolbar* nil)))

(lem:define-command sdl3-toggle-toolbar () ()
  "Show or hide the SDL3 frontend's toolbar."
  (if (toolbar-shown-p)
      (hide-toolbar)
      (show-toolbar)))

(lem:add-hook lem:*after-init-hook*
              (lambda ()
                (when (and (lem:config :sdl3-toolbar) (display:current-display))
                  (show-toolbar))))
