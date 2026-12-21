(defpackage :lem-sdl3/ui-dialog
  (:use :cl)
  (:local-nicknames (:chrome :lem-sdl3/chrome)
                    (:ui :lem-sdl3/ui-layout)
                    (:ui-surface :lem-sdl3/ui-surface))
  (:export :dialog
           :show-dialog
           :close-dialog
           :focused-p
           :field-value
           :text-field
           :handle-dialog-key)
  (:documentation "Modal dialogs for the SDL3 frontend: an overlay over the
whole window, built from ui-layout elements, that has the keyboard and the
mouse until it closes.  Tab and Shift-Tab move the focus among the elements
that can be clicked, Return clicks the focused one, Escape and C-g cancel,
and text fields take what is typed."))
(in-package :lem-sdl3/ui-dialog)

(defclass dialog (ui-surface:ui-surface)
  ((focus :initform nil
          :accessor dialog-focus
          :documentation "The id of the focused element, or NIL.")
   (fields :initform (make-hash-table :test 'equal)
           :reader dialog-fields
           :documentation "The text of each text field, by id.")
   (default :initarg :default
            :initform nil
            :reader dialog-default
            :documentation "The id of the element Return clicks while a text
field has the focus, such as an OK button's, or NIL.")
   (tag :initform (gensym "DIALOG")
        :reader dialog-tag
        :documentation "The catch tag close-dialog throws to."))
  (:default-initargs :side :overlay)
  (:documentation "A modal dialog: a ui-surface over the whole window with
keyboard focus and text fields."))

(defun focused-p (dialog id)
  "True if DIALOG's element ID has the keyboard focus."
  (equal id (dialog-focus dialog)))

(defun field-value (dialog id)
  "The text in DIALOG's text field ID."
  (values (gethash id (dialog-fields dialog) "")))

(defun (setf field-value) (value dialog id)
  (setf (gethash id (dialog-fields dialog)) value))

(defun close-dialog (dialog value)
  "Close DIALOG, making show-dialog return VALUE.  Call it from DIALOG's
on-click functions."
  (throw (dialog-tag dialog) value))

(defun text-field (dialog id &key (width 200) (scale 1) (color "#e6e6e6")
                                  (background "#1e2227") (border "#5c6370")
                                  (focus-border "#61afef"))
  "Return a single-line text field element showing DIALOG's field ID, with a
caret while it has the focus.  Clicking it focuses it."
  (let ((focused (focused-p dialog id)))
    (ui:element :id id :width (* width scale) :padding (list (* 4 scale) (* 6 scale))
                :background background :radius (* 4 scale) :clip t
                :border-color (if focused focus-border border) :border-width scale
                :on-click (lambda () (setf (dialog-focus dialog) id))
                :children (list (ui:text-element (if focused
                                                     (format nil "~A|" (field-value dialog id))
                                                     (field-value dialog id))
                                                 :color color)))))

(defun focusable-elements (dialog)
  "The elements of DIALOG that can be clicked, in the order they are drawn."
  (alexandria:when-let ((root (ui-surface:ui-surface-root dialog)))
    (remove-if-not #'ui:element-on-click (ui:elements-in-draw-order root))))

(defun find-focusable (dialog id)
  (find id (focusable-elements dialog) :key #'ui:element-id :test #'equal))

(defun move-focus (dialog step)
  "Move DIALOG's focus STEP focusable elements on, around the ends."
  (let* ((ids (mapcar #'ui:element-id (focusable-elements dialog)))
         (position (position (dialog-focus dialog) ids :test #'equal)))
    (when ids
      (setf (dialog-focus dialog)
            (nth (mod (if position (+ position step) (if (plusp step) 0 -1))
                      (length ids))
                 ids)))))

(defun click (dialog id)
  (alexandria:when-let ((element (find-focusable dialog id)))
    (funcall (ui:element-on-click element))))

(defun handle-dialog-key (dialog key)
  "Act on KEY, read while DIALOG is up."
  (let ((focus (dialog-focus dialog)))
    (cond ((or (lem:match-key key :sym "Escape") (lem:match-key key :ctrl t :sym "g"))
           (close-dialog dialog nil))
          ((lem:match-key key :sym "Tab") (move-focus dialog 1))
          ((lem:match-key key :shift t :sym "Tab") (move-focus dialog -1))
          ((lem:match-key key :sym "Return")
           (click dialog (if (nth-value 1 (gethash focus (dialog-fields dialog)))
                             (dialog-default dialog)
                             focus)))
          ((not (nth-value 1 (gethash focus (dialog-fields dialog)))))
          ((lem:match-key key :sym "Backspace")
           (let ((text (field-value dialog focus)))
             (setf (field-value dialog focus) (subseq text 0 (max 0 (1- (length text)))))))
          (t
           (alexandria:when-let ((character (lem:insertion-key-p key)))
             (setf (field-value dialog focus)
                   (concatenate 'string (field-value dialog focus) (string character))))))))

(defmethod chrome:surface-passes-drag-p ((dialog dialog) x y)
  "Let a drag at X, Y, where DIALOG has nothing of its own but its
full-window root, drag the window from what is under it, such as the title
bar: not on its panel, a label or anything else it draws, with an id or
not."
  (alexandria:when-let ((root (ui-surface:ui-surface-root dialog)))
    (notany (lambda (element)
              (and (not (eq element root))
                   (multiple-value-bind (left top width height) (ui:element-box element)
                     (and (<= left x) (< x (+ left width))
                          (<= top y) (< y (+ top height))))))
            (ui:elements-in-draw-order root))))

(defmethod chrome:surface-mouse-event :after ((dialog dialog) kind x y button)
  ;; A press on something that can be clicked focuses it, as Tab would.
  (when (and (eq kind :down) (eq button :button-1))
    (alexandria:when-let ((pressed (ui-surface:ui-surface-pressed dialog)))
      (when (find-focusable dialog pressed)
        (setf (dialog-focus dialog) pressed)))))

(defun show-dialog (build &key fields default focus)
  "Show a modal dialog over the window and return what it is closed with
(see close-dialog), or NIL if it is cancelled.  BUILD is called every frame
with the dialog, its width and height in pixels and the display's scale, and
returns its elements, usually a box growing to the window with the dialog
floating in it.  FIELDS is a plist of the text fields' ids and their first
text, DEFAULT the id of the element Return clicks from a text field, and
FOCUS the id focused first, by default the first that can be clicked.  Call
it on the editor thread, from a command."
  (let ((dialog (make-instance 'dialog :build build :default default)))
    (loop :for (id value) :on fields :by #'cddr
          :do (setf (field-value dialog id) value))
    (chrome:register-surface dialog)
    (unwind-protect
         (catch (dialog-tag dialog)
           (lem:redraw-display)
           (setf (dialog-focus dialog) (or focus (dialog-focus dialog)))
           (unless (dialog-focus dialog)
             (move-focus dialog 1))
           (loop
             (lem:redraw-display)
             (handle-dialog-key dialog (lem:read-key))))
      (chrome:unregister-surface dialog)
      (lem:redraw-display))))
