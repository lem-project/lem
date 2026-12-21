(defpackage :lem-sdl3/tests/ui-dialog
  (:use :cl :rove)
  (:local-nicknames (:ui :lem-sdl3/ui-layout)
                    (:ui-dialog :lem-sdl3/ui-dialog)
                    (:ui-surface :lem-sdl3/ui-surface)))
(in-package :lem-sdl3/tests/ui-dialog)

(defun measure (string font)
  (declare (ignore font))
  (values (* 10 (length string)) 20))

(defun build (dialog width height scale)
  "A name field and OK and Cancel buttons, floating in the middle."
  (declare (ignore width height))
  (flet ((button (id label value)
           (ui:element :id id :padding 4
                       :on-click (lambda () (ui-dialog:close-dialog dialog value))
                       :children (list (ui:text-element label)))))
    (ui:element :width :grow :height :grow
                :children (list (ui:element :direction :column :floating '(:attach :center)
                                            :children (list (ui-dialog:text-field dialog :name :scale scale)
                                                            (button :ok "OK" :ok)
                                                            (button :cancel "Cancel" :cancel)))))))

(defun make-dialog ()
  (let ((dialog (make-instance 'ui-dialog:dialog :build #'build :default :ok)))
    (setf (ui-dialog:field-value dialog :name) "")
    (ui-surface:lay-out-surface dialog 400 300 1 #'measure)
    dialog))

(defun press (dialog &rest key-args)
  "Press the key KEY-ARGS make in DIALOG, and return :OPEN, or what the
dialog is closed with."
  (catch (ui-dialog::dialog-tag dialog)
    (ui-dialog:handle-dialog-key dialog (apply #'lem:make-key key-args))
    :open))

(deftest tab-moves-the-focus-around
  (let ((dialog (make-dialog)))
    (press dialog :sym "Tab")
    (ok (ui-dialog:focused-p dialog :name) "from nothing to the first")
    (press dialog :sym "Tab")
    (ok (ui-dialog:focused-p dialog :ok))
    (press dialog :shift t :sym "Tab")
    (ok (ui-dialog:focused-p dialog :name) "Shift-Tab goes back")
    (press dialog :shift t :sym "Tab")
    (ok (ui-dialog:focused-p dialog :cancel) "and round the end")))

(deftest text-fields-take-what-is-typed
  (let ((dialog (make-dialog)))
    (press dialog :sym "Tab")
    (press dialog :sym "a")
    (press dialog :sym "Space")
    (press dialog :sym "B")
    (ok (equal (ui-dialog:field-value dialog :name) "a B"))
    (press dialog :sym "Backspace")
    (ok (equal (ui-dialog:field-value dialog :name) "a "))
    (press dialog :sym "Tab")
    (press dialog :sym "x")
    (ok (equal (ui-dialog:field-value dialog :name) "a ") "only while it has the focus")))

(deftest return-and-escape-close-it
  (let ((dialog (make-dialog)))
    (press dialog :sym "Tab")
    (ok (eq :ok (press dialog :sym "Return")) "Return in a field clicks the default")
    (press dialog :sym "Tab")
    (press dialog :sym "Tab")
    (ok (ui-dialog:focused-p dialog :cancel))
    (ok (eq :cancel (press dialog :sym "Return")) "elsewhere it clicks the focused element")
    (ok (null (press dialog :sym "Escape")) "Escape cancels")
    (ok (null (press dialog :ctrl t :sym "g")) "and so does C-g")))

(deftest a-press-focuses
  (let ((dialog (make-dialog)))
    (multiple-value-bind (x y) (ui:element-box (ui-dialog::find-focusable dialog :cancel))
      (lem-sdl3/chrome:surface-mouse-event dialog :down (+ x 2) (+ y 2) :button-1))
    (ok (ui-dialog:focused-p dialog :cancel))))

(deftest a-drag-passes-only-off-what-the-dialog-draws
  (let* ((dialog (make-dialog))
         (panel (second (ui:elements-in-draw-order (ui-surface:ui-surface-root dialog)))))
    (ok (lem-sdl3/chrome:surface-passes-drag-p dialog 2 2)
        "a drag on the empty root may drag the window from what is under it")
    (multiple-value-bind (x y) (ui:element-box (ui-dialog::find-focusable dialog :ok))
      (ng (lem-sdl3/chrome:surface-passes-drag-p dialog (+ x 2) (+ y 2)) "not on a button"))
    (multiple-value-bind (x y width height) (ui:element-box panel)
      (let ((corner-x (+ x width -1))
            (corner-y (+ y height -1)))
        (ok (null (ui-surface:element-under dialog corner-x corner-y))
            "the panel's corner, beside the narrower buttons, has no element with an id")
        (ng (lem-sdl3/chrome:surface-passes-drag-p dialog corner-x corner-y)
            "but is still the dialog's: a drag there does not pass")))))
