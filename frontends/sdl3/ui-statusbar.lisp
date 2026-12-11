(defpackage :lem-sdl3/ui-statusbar
  (:use :cl)
  (:local-nicknames (:chrome :lem-sdl3/chrome)
                    (:display :lem-sdl3/display)
                    (:theme :lem-sdl3/ui-theme)
                    (:tooltip :lem-sdl3/ui-tooltip)
                    (:ui :lem-sdl3/ui-layout))
  (:export :*statusbar-items*
           :show-statusbar
           :hide-statusbar
           :statusbar-shown-p
           :sdl3-toggle-statusbar
           :status-item
           :status-window)
  (:documentation "A status bar along the bottom of the SDL3 window, after
Zed's: the cursor's line and column, the indentation, line endings,
encoding and major mode of the current buffer at the right, and room at the
left for buttons other chrome adds (see *statusbar-items*)."))
(in-package :lem-sdl3/ui-statusbar)

(defvar *statusbar-items*
  '((:right cursor-position)
    (:right indentation)
    (:right line-endings)
    (:right encoding)
    (:right language))
  "The status bar's items, each (SIDE FUNCTION): SIDE is :LEFT or :RIGHT and
FUNCTION is called with the surface, the colours (see
lem-sdl3/ui-theme:theme-colors) and the display's scale, of the window
status-window gives, to return an element, a list of elements, or NIL for
none.  Each side's items go
in this order, left to right.")

(defvar *statusbar* nil
  "The status bar's surface while it is shown, or NIL.")

(defparameter *statusbar-height* 28
  "The status bar's height in window coordinates (points on macOS).")

(defvar *tooltips* (make-hash-table :test 'equal)
  "The tooltip of each status bar item, by its element id, as (TEXT
COMMAND), from the last frame.")

(defclass statusbar (tooltip:tooltip-surface) ()
  (:default-initargs :side :bottom :order -10)
  (:documentation "The status bar's surface."))

(defmethod tooltip:element-tooltip ((statusbar statusbar) id)
  (alexandria:when-let ((tooltip (gethash id *tooltips*)))
    (destructuring-bind (text command) tooltip
      (values text (and command (tooltip:command-keys command))))))

(defun status-item (surface id colors scale text &key command tooltip on-click icon selected)
  "A ghost button for the status bar: TEXT, muted, or the Font Awesome ICON
in its place, in the accent colour while SELECTED, that runs COMMAND or
calls ON-CLICK when clicked and shows TOOLTIP (with COMMAND's key) when the
pointer rests on it."
  (setf (gethash id *tooltips*) (and tooltip (list tooltip command)))
  (theme:ghost-button surface id colors
                      (list (if icon
                                (theme:icon-text icon (theme:color colors (if selected :accent :muted)))
                                (ui:text-element text :color (theme:color colors :muted))))
                      :padding (list (* 2 scale) (* 6 scale)) :radius (* 4 scale)
                      :selected selected
                      :on-click (or on-click
                                    (and command
                                         (lambda ()
                                           (lem:call-command command nil)
                                           (lem:redraw-display))))))

(defun status-window ()
  "The window the status bar tells of: the current one, or while a prompt
is open, the window it was opened from."
  (let ((window (lem:current-window)))
    (if (lem:floating-window-p window)
        (alexandria:if-let ((prompt (lem/prompt-window:current-prompt-window)))
          (lem:caller-of-prompt-window prompt)
          window)
        window)))

(defun status-buffer ()
  "The buffer of the status window (see status-window)."
  (lem:window-buffer (status-window)))

(defun cursor-position (surface colors scale)
  "The cursor's line and column, as Zed shows them."
  (let ((point (lem:window-point (status-window))))
    (status-item surface :position colors scale
                 (format nil "~D:~D" (lem:line-number-at-point point)
                         (1+ (lem:point-column point)))
                 :command 'lem:goto-line :tooltip "Go to Line")))

(defun indentation (surface colors scale)
  "Tabs or spaces, and how wide."
  (let ((buffer (status-buffer)))
    (status-item surface :indentation colors scale
                 (format nil "~:[Spaces~;Tabs~]: ~D"
                         (lem:variable-value 'lem:indent-tabs-mode :default buffer)
                         (lem:variable-value 'lem:tab-width :default buffer))
                 :tooltip "Indentation")))

(defun line-endings (surface colors scale)
  "The line endings the buffer is saved with."
  (alexandria:when-let ((encoding (lem:buffer-encoding (status-buffer))))
    (status-item surface :line-endings colors scale
                 (string-upcase (string (lem:encoding-end-of-line encoding)))
                 :tooltip "Line Endings")))

(defun encoding-name (encoding)
  (string-upcase (if (typep encoding 'lem/buffer/encodings:internal-encoding)
                     (string (lem/buffer/encodings:encoding-external-format encoding))
                     (string (class-name (class-of encoding))))))

(defun encoding (surface colors scale)
  "The buffer's character encoding."
  (alexandria:when-let ((encoding (lem:buffer-encoding (status-buffer))))
    (status-item surface :encoding colors scale (encoding-name encoding)
                 :tooltip "Encoding")))

(defun language (surface colors scale)
  "The buffer's major mode."
  (status-item surface :language colors scale
               (lem:mode-name (lem:buffer-major-mode (status-buffer)))
               :tooltip "Major Mode"))

(defun side-items (side surface colors scale)
  "The elements of the items of *statusbar-items* on SIDE: an item's
function may return one element, a list of them, or NIL."
  (loop :for (item-side function) :in *statusbar-items*
        :when (eq side item-side)
          :append (let ((result (funcall function surface colors scale)))
                    (if (listp result) result (list result)))))

(defun build-statusbar (surface width height scale)
  "The status bar's elements: a one-point rule along its top over a row of
items."
  (declare (ignore width height))
  (let ((colors (theme:theme-colors (display:current-display))))
    (ui:element :direction :column :width :grow :height :grow
                :background (theme:color colors :surface)
                :children
                (list (theme:hairline colors scale)
                      (ui:element :width :grow :height :grow :align-y :center
                                  :padding (list 0 (* 6 scale)) :gap (* 2 scale)
                                  :children (append (side-items :left surface colors scale)
                                                    (list (ui:element :width :grow))
                                                    (side-items :right surface colors scale)))))))

(defun statusbar-shown-p ()
  "True if the status bar is shown."
  (not (null *statusbar*)))

(defun show-statusbar ()
  "Show the status bar along the bottom of the window."
  (unless *statusbar*
    (setf *statusbar* (make-instance 'statusbar :size *statusbar-height*
                                                :build #'build-statusbar))
    (chrome:register-surface *statusbar*)))

(defun hide-statusbar ()
  "Hide the status bar, giving its room back to the editor."
  (alexandria:when-let ((statusbar *statusbar*))
    (tooltip:forget-surface statusbar)
    (setf *statusbar* nil)
    (chrome:unregister-surface statusbar)))

(lem:define-command sdl3-toggle-statusbar () ()
  "Show or hide the SDL3 frontend's status bar."
  (if (statusbar-shown-p)
      (hide-statusbar)
      (show-statusbar)))

(lem:add-hook lem:*after-init-hook*
              (lambda ()
                (when (and (lem:config :sdl3-statusbar t) (display:current-display))
                  (show-statusbar))))
