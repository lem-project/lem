(defpackage :lem-sdl3/ui-tooltip
  (:use :cl)
  (:local-nicknames (:chrome :lem-sdl3/chrome)
                    (:display :lem-sdl3/display)
                    (:theme :lem-sdl3/ui-theme)
                    (:ui :lem-sdl3/ui-layout)
                    (:ui-render :lem-sdl3/ui-render)
                    (:ui-surface :lem-sdl3/ui-surface))
  (:export :*tooltip-delay*
           :tooltip-surface
           :element-tooltip
           :command-keys
           :current-tooltip
           :forget-surface)
  (:documentation "Tooltips for chrome, after Zed's: resting the pointer on
an element for a moment shows a small box beside it with its name and key
binding.  Once one is up, the next element's shows at once, so it follows
the pointer along a row; a press hides it until the pointer moves on."))
(in-package :lem-sdl3/ui-tooltip)

(defparameter *tooltip-delay* 500
  "Milliseconds the pointer rests on an element before its tooltip shows.")

(defvar *tooltip* nil
  "The tooltip shown, as (SURFACE ID TEXT KEYS), or NIL.")

(defvar *pending* nil
  "The (SURFACE . ID) whose tooltip the timer will show, or that a press
silenced, or NIL.")

(defvar *timer* nil
  "The timer that will show the pending tooltip, or NIL.")

(defvar *overlay* nil
  "The overlay the tooltip is drawn on, which the mouse passes through,
registered while a tooltip is shown.")

(defclass tooltip-surface (ui-surface:ui-surface) ()
  (:documentation "A ui-surface whose elements have tooltips, which
element-tooltip gives."))

(defgeneric element-tooltip (surface id)
  (:documentation "The tooltip of SURFACE's element ID, as values TEXT and
KEYS (a key binding as text, or NIL), or NIL for none.  Called on the editor
thread.")
  (:method (surface id)
    (declare (ignore surface id))
    nil))

(defun command-keys (command)
  "The first key sequence bound to COMMAND in the global keymap, as text, or
NIL."
  (alexandria:when-let ((keyseq (first (lem:collect-command-keybindings
                                        command lem:*global-keymap*))))
    (lem:keyseq-to-string keyseq)))

(defun current-tooltip ()
  "The tooltip shown, as (SURFACE ID TEXT KEYS), or NIL."
  *tooltip*)

(defun redraw ()
  (lem:send-event #'lem:redraw-display))

(defun tooltip-side (surface)
  "Where a tooltip goes from SURFACE's elements: above them on the bottom
edge, below them elsewhere."
  (if (eq (chrome:surface-side surface) :bottom) :above :below))

(defun build-tooltip (width scale)
  "The overlay's elements: the tooltip, beside its element, kept inside the
window WIDTH pixels wide."
  (let* ((display (display:current-display))
         (children
           (when *tooltip*
             (destructuring-bind (surface id text keys) *tooltip*
               (alexandria:when-let*
                   ((root (ui-surface:ui-surface-root surface))
                    (element (find id (ui:elements-in-draw-order root)
                                   :key #'ui:element-id :test #'equal))
                    (origin (let ((origin (multiple-value-list
                                           (chrome:surface-origin surface display))))
                              (and (first origin) origin))))
                 (let* ((colors (theme:theme-colors display))
                        (measure (ui-render:display-measure-function display))
                        (padding-x (* 8 scale))
                        (gap (* 8 scale))
                        (text-height (nth-value 1 (funcall measure text :ui)))
                        (box-width (+ (* 2 padding-x) (* 2 scale)
                                      (funcall measure text :ui)
                                      (if keys (+ gap (funcall measure keys :ui)) 0)))
                        (box-height (+ text-height (* 10 scale)))
                        (x (+ (first origin) (ui:element-x element)
                              (/ (- (ui:element-width element) box-width) 2)))
                        (y (if (eq (tooltip-side surface) :above)
                               (- (+ (second origin) (ui:element-y element))
                                  box-height (* 6 scale))
                               (+ (second origin) (ui:element-y element)
                                  (ui:element-height element) (* 6 scale)))))
                   (list (ui:element
                          :floating (list :attach :top-left
                                          :offset-x (round (alexandria:clamp
                                                            x (* 4 scale)
                                                            (max (* 4 scale)
                                                                 (- width box-width (* 4 scale)))))
                                          :offset-y (round y))
                          :padding (list (* 5 scale) padding-x) :gap gap :align-y :center
                          :background (theme:color colors :surface)
                          :border-color (theme:color colors :border) :border-width scale
                          :radius (* 6 scale)
                          :children (list (ui:text-element text :color (theme:color colors :text))
                                          (when keys
                                            (ui:text-element keys
                                                             :color (theme:color colors :faint))))))))))))
    (ui:element :width :grow :height :grow :children children)))

(defun show-overlay ()
  (unless *overlay*
    (setf *overlay* (make-instance 'ui-surface:ui-surface
                                   :side :overlay :hit-test-p nil :order 100
                                   :build (lambda (surface width height scale)
                                            (declare (ignore surface height))
                                            (build-tooltip width scale))))
    (chrome:register-surface *overlay*)))

(defun hide-overlay ()
  (alexandria:when-let ((overlay *overlay*))
    (setf *overlay* nil)
    (chrome:unregister-surface overlay)))

(defun show-tooltip (surface id)
  "Show the tooltip of SURFACE's element ID, if the pointer is still on it."
  (setf *pending* nil
        *timer* nil)
  (when (equal id (ui-surface:ui-surface-hovered surface))
    (multiple-value-bind (text keys) (element-tooltip surface id)
      (when text
        (setf *tooltip* (list surface id text keys))
        (when (chrome:surface-registered-p surface)
          (show-overlay))
        (redraw)))))

(defun cancel-tooltip ()
  "Hide the tooltip and forget the one pending."
  (alexandria:when-let ((timer *timer*))
    (lem:stop-timer timer)
    (setf *timer* nil))
  (setf *pending* nil)
  (when *tooltip*
    (setf *tooltip* nil)
    (redraw))
  (hide-overlay))

(defun schedule-tooltip (surface id)
  "Show the tooltip of SURFACE's element ID after *tooltip-delay*, or at
once if another tooltip is up."
  (let ((showing *tooltip*))
    (cancel-tooltip)
    (setf *pending* (cons surface id))
    (if (or showing (zerop *tooltip-delay*))
        (show-tooltip surface id)
        (setf *timer*
              (lem:start-timer (lem:make-timer (lambda () (show-tooltip surface id))
                                               :name "chrome tooltip")
                               *tooltip-delay*)))))

(defun forget-surface (surface)
  "Hide SURFACE's tooltip, if it has one up or pending, as it goes away."
  (when (or (eq surface (first *tooltip*)) (eq surface (car *pending*)))
    (cancel-tooltip)))

(defmethod chrome:surface-mouse-event :after ((surface tooltip-surface) kind x y button)
  (declare (ignore x y button))
  (let ((id (ui-surface:ui-surface-hovered surface)))
    (cond ((eq kind :down)
           (cancel-tooltip)
           (setf *pending* (cons surface id)))
          ((or (member kind '(:leave :wheel))
               (ui-surface:ui-surface-pressed surface)
               (null id))
           (when (or (eq surface (first *tooltip*)) (eq surface (car *pending*)))
             (cancel-tooltip)))
          ((or (equal (cons surface id) *pending*)
               (and (eq surface (first *tooltip*)) (equal id (second *tooltip*)))))
          (t (schedule-tooltip surface id)))))
