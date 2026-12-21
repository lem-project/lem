(defpackage :lem/popup-menu
  (:use :cl :lem)
  (:export :write-header
           :get-focus-item
           :apply-print-spec
           :popup-menu-attribute
           :non-focus-popup-menu-attribute)
  #+sbcl
  (:lock t))
(in-package :lem/popup-menu)

(defclass popup-menu ()
  ((buffer
    :initarg :buffer
    :accessor popup-menu-buffer)
   (window
    :initarg :window
    :accessor popup-menu-window)
   (focus-overlay
    :initarg :focus-overlay
    :accessor popup-menu-focus-overlay)
   (action-callback
    :initarg :action-callback
    :accessor popup-menu-action-callback)
   (focus-attribute
    :initarg :focus-attribute
    :accessor popup-menu-focus-attribute)
   (keyboard-line
    :initform nil
    :accessor popup-menu-keyboard-line
    :documentation "While the mouse is over the menu, the line the focus
was on before it came, which the focus goes back to when it leaves; NIL
otherwise.")))

(define-attribute popup-menu-attribute
  (t :foreground "white" :background "RoyalBlue"))
(define-attribute non-focus-popup-menu-attribute)

(defun focus-point (popup-menu)
  (buffer-point (popup-menu-buffer popup-menu)))

(defun make-focus-overlay (point focus-attribute)
  (make-line-overlay point focus-attribute))

(defun update-focus-overlay (popup-menu point)
  "Refresh the focus highlight so it tracks POINT in POPUP-MENU.
Deletes any previous overlay, clears stray overlays, and creates a new
focus overlay unless POINT is on the header line."
  (alexandria:when-let ((focus-overlay (popup-menu-focus-overlay popup-menu)))
    (delete-overlay focus-overlay))
  (clear-overlays (popup-menu-buffer popup-menu))
  (unless (header-point-p point)
    (setf (popup-menu-focus-overlay popup-menu)
          (make-focus-overlay point (popup-menu-focus-attribute popup-menu)))))

(defgeneric write-header (print-spec point)
  (:method (print-spec point)))

(defgeneric apply-print-spec (print-spec point item)
  (:documentation "Applies the function `print-spec` to an `item` at `point`.  Typically this
will get the string representation of `item` and insert it at `point` (the default method implemented below)")
  (:method ((print-spec function) point item)
    (let ((string (funcall print-spec item)))
      (insert-string point string))))

(defun click-item (window point)
  "Select the item at POINT of the popup menu WINDOW shows, as if it had
been moved to and chosen with the keyboard."
  (alexandria:when-let ((popup-menu (buffer-value (window-buffer window) 'popup-menu)))
    (move-focus popup-menu (lambda (focus-point) (move-point focus-point point)))
    (popup-menu-select popup-menu)))

(defun hover-item (window point)
  "Move the focus of the popup menu WINDOW shows to the item at POINT, so
that the item under the mouse is highlighted, until the mouse leaves."
  (alexandria:when-let ((popup-menu (buffer-value (window-buffer window) 'popup-menu)))
    (unless (header-point-p point)
      (unless (popup-menu-keyboard-line popup-menu)
        (setf (popup-menu-keyboard-line popup-menu)
              (line-number-at-point (focus-point popup-menu))))
      (shift-focus popup-menu (lambda (focus-point) (move-point focus-point point))))))

(defun leave-menu (window)
  "Give the focus of the popup menu WINDOW shows back to the item the
keyboard left it on, now that the mouse has left the menu."
  (alexandria:when-let* ((popup-menu (buffer-value (window-buffer window) 'popup-menu))
                         (line (popup-menu-keyboard-line popup-menu)))
    (setf (popup-menu-keyboard-line popup-menu) nil)
    (shift-focus popup-menu (lambda (focus-point) (move-to-line focus-point line)))))

(defun insert-items (point items print-spec)
  (with-point ((start point :right-inserting))
    (loop :for (item . continue-p) :on items
          :do (move-point start point)
              (apply-print-spec print-spec point item)
              (line-end point)
              (put-text-property start point :item item)
              ;; Unless the print spec made the item clickable or hoverable its
              ;; own way.
              (unless (text-property-at start :click-callback)
                (put-text-property start point :click-callback #'click-item))
              (unless (text-property-at start :hover-callback)
                (put-text-property start point :hover-callback #'hover-item))
              (when continue-p
                (insert-character point #\newline)))
    (buffer-start point)))

(defun get-focus-item (popup-menu)
  (alexandria:when-let (p (focus-point popup-menu))
    (text-property-at (line-start p) :item)))

(defun make-menu-buffer ()
  (make-buffer "*popup menu*" :enable-undo-p nil :temporary t))

(defun buffer-start-line (buffer)
  (buffer-value buffer 'start-line))

(defun (setf buffer-start-line) (line buffer)
  (setf (buffer-value buffer 'start-line) line))

(defun setup-menu-buffer (buffer items print-spec focus-attribute &optional last-line)
  (clear-overlays buffer)
  (erase-buffer buffer)
  (setf (variable-value 'line-wrap :buffer buffer) nil)
  (let ((point (buffer-point buffer)))
    (write-header print-spec point)
    (let* ((header-exists (< 0 (length (buffer-text buffer))))
           (start-line (if header-exists
                           (1+ (line-number-at-point point))
                           1)))
      (when (and header-exists
                 (< 0 (length items)))
        (insert-character point #\newline))
      (setf (buffer-start-line buffer) start-line)
      (insert-items point items print-spec)
      (buffer-start point)
      (when header-exists
        (move-to-line point start-line))
      (when last-line (move-to-line point last-line))
      (let ((focus-overlay (make-focus-overlay point focus-attribute))
            (width (lem/popup-window::compute-buffer-width buffer)))
        (values width
                focus-overlay
                (+ (1- start-line)
                   (length items)))))))

(defparameter *style* '(:use-border t :offset-y 0))

(defmethod lem-if:display-popup-menu (implementation items
                                      &key action-callback
                                           print-spec
                                           (style *style*)
                                           (max-display-items 20))
  (let ((style (lem/popup-window::ensure-style style))
        (focus-attribute (ensure-attribute 'popup-menu-attribute))
        (non-focus-attribute (ensure-attribute 'non-focus-popup-menu-attribute))
        (buffer (make-menu-buffer)))
    (multiple-value-bind (menu-width focus-overlay height)
        (setup-menu-buffer buffer
                           items
                           print-spec
                           focus-attribute)
      (let ((window (lem/popup-window::make-popup-window
                     :source-window (current-window)
                     :buffer buffer
                     :width menu-width
                     :height (min max-display-items height)
                     :style (lem/popup-window::merge-style
                             style
                             :background-color (or (lem/popup-window::style-background-color style)
                                                   (attribute-background
                                                    non-focus-attribute))
                             :cursor-invisible t))))
        (setf (buffer-value buffer :mouse-leave-callback) #'leave-menu)
        (setf (buffer-value buffer 'popup-menu)
              (make-instance 'popup-menu
                             :buffer buffer
                             :window window
                             :focus-overlay focus-overlay
                             :action-callback action-callback
                             :focus-attribute focus-attribute))))))

(defmethod lem-if:popup-menu-update (implementation popup-menu items &key print-spec (max-display-items 20) keep-focus)
  (when popup-menu
    ;; The items change: where the keyboard left the focus is gone.
    (setf (popup-menu-keyboard-line popup-menu) nil)
    (let ((last-line (line-number-at-point (buffer-point (popup-menu-buffer popup-menu)))))
      (multiple-value-bind (menu-width focus-overlay height)
          (setup-menu-buffer (popup-menu-buffer popup-menu)
                             items
                             print-spec
                             (popup-menu-focus-attribute popup-menu)
                             (when keep-focus last-line))
        (setf (popup-menu-focus-overlay popup-menu) focus-overlay)
        (let ((source-window (current-window)))
          (when (eq source-window
                    (frame-prompt-window (current-frame)))
            ;; prompt-window内でcompletion-windowを出している場合,
            ;; completion-windowの位置を決める前にprompt-windowの調整を先にしておかないとずれるため,
            ;; ここで更新する
            (lem-core::update-floating-prompt-window (current-frame)))
          (lem/popup-window::update-popup-window :source-window source-window
                                                 :width menu-width
                                                 :height (min max-display-items height)
                                                 :destination-window (popup-menu-window popup-menu)))))
    (when (header-point-p (focus-point popup-menu))
      (move-to-line (focus-point popup-menu)
                    (buffer-start-line (popup-menu-buffer popup-menu))))
    (update-focus-overlay popup-menu (focus-point popup-menu))))

(defmethod lem-if:popup-menu-quit (implementation popup-menu)
  (delete-window (popup-menu-window popup-menu))
  (delete-buffer (popup-menu-buffer popup-menu)))

(defun header-point-p (point)
  (< (line-number-at-point point)
     (buffer-start-line (point-buffer point))))

(defun move-focus (popup-menu function)
  "Move POPUP-MENU's focus with FUNCTION, which moves the point it is given,
as the keyboard does: where it goes stays when the mouse leaves the menu."
  (setf (popup-menu-keyboard-line popup-menu) nil)
  (shift-focus popup-menu function))

(defun shift-focus (popup-menu function)
  "Move POPUP-MENU's focus with FUNCTION, which moves the point it is given,
to an item, and highlight that item."
  (alexandria:when-let (point (focus-point popup-menu))
    (funcall function point)
    (line-start point)
    (window-see (popup-menu-window popup-menu))
    (let ((buffer (point-buffer point)))
      (when (header-point-p point)
        (move-to-line point (buffer-start-line buffer))))
    (update-focus-overlay popup-menu point)))

(defmethod lem-if:popup-menu-down (implementation popup-menu)
  (move-focus
   popup-menu
   (lambda (point)
     (unless (line-offset point 1)
       (buffer-start point)))))

(defmethod lem-if:popup-menu-up (implementation popup-menu)
  (move-focus
   popup-menu
   (lambda (point)
     (unless (line-offset point -1)
       (buffer-end point))
     (when (header-point-p point)
       (buffer-end point)))))

(defmethod lem-if:popup-menu-first (implementation popup-menu)
  (move-focus
   popup-menu
   (lambda (point)
     (buffer-start point))))

(defmethod lem-if:popup-menu-last (implementation popup-menu)
  (move-focus
   popup-menu
   (lambda (point)
     (buffer-end point))))

(defmethod lem-if:popup-menu-select (implementation popup-menu)
  (alexandria:when-let ((f (popup-menu-action-callback popup-menu))
                        (item (get-focus-item popup-menu)))
    (funcall f item)))
