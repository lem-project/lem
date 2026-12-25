(defpackage :lem-dashboard
  (:use :cl :lem)
  (:export :open-dashboard
           :*open-dashboard-function*
           :*dashboard-mode-keymap*
           :*dashboard-enable*
           :*dashboard-buffer-name*
           :*dashboard-layout*
           :dashboard-move-to-recent-projects
           :dashboard-move-to-recent-files
           :dashboard-next-item
           :dashboard-previous-item
           :dashboard-selected-row
           :dashboard-open-selected-item
           :dashboard-item-shown-entries
           :set-dashboard
           :set-default-dashboard
           :create-centered-string
           :insert-splash-image
           :refresh-dashboard
           ;; Items, for frontends that draw the dashboard their own way.
           :dashboard-item
           :dashboard-splash
           :dashboard-url
           :dashboard-working-dir
           :dashboard-footer-message
           :dashboard-command
           :dashboard-recent-projects
           :dashboard-recent-files
           :item-attribute
           :display-text
           :action-command
           :url
           :project-count
           :file-count
           :splash-texts
           :selected-splash
           :messages
           :selected-message
           :split-display-text)
  (:local-nicknames (:button :lem/button))
  (:documentation "The dashboard is composed of multiple DASHBOARD-ITEM of different kinds (a list of files, a URL, a clickable link… see them in dashboard-items.lisp).

   The default dashboard is defined in default-dashboard.lisp.

   To change the layout, pass SET-DASHBOARD a list of items (which eventually sets *dashboard-layout*). See also REDRAW-DASHBOARD."))

(in-package :lem-dashboard)

(defvar *dashboard-buffer-name* "*dashboard*"
  "The name of the dashboard's buffer.")
(defvar *dashboard-enable* t)
(defvar *dashboard-mode-keymap* (make-keymap :description '*dashboard-mode-keymap*))
(defvar *open-dashboard-function* nil
  "A function of no arguments that open-dashboard calls first, for a
frontend that shows the dashboard its own way, as a window of its own.  It
returns true if it showed the dashboard; NIL leaves it to the dashboard's
buffer, as when this is NIL.")
(defvar *dashboard-layout* nil
  "List of dashboard-item instances; will be drawn in order.")

(defun create-centered-string (str)
  "Creates a 'centered' string by padding with space to fill the screen width halfway."
  (let* ((padding (max 0 (floor (- (window-width (current-window)) (length str)) 2)))
         (spaces (make-string padding :initial-element #\Space)))
    (concatenate 'string spaces str)))

(defclass dashboard-item ()
  ((item-attribute
    :initarg :item-attribute
    :accessor item-attribute
    :initform 'document-text-attribute
    :documentation "Attribute to use when drawing this item.")
   (top-margin
    :initarg :top-margin
    :accessor top-margin
    :initform 0
    :documentation "The amount of vertical space (lines) to apply before the item.")
   (bottom-margin
    :initarg :bottom-margin
    :accessor bottom-margin
    :initform 1
    :documentation "The amount of vertical space (lines) to apply after the item.")
   (action
    :initarg :action
    :accessor action
    :initform nil
    :documentation "Function to execute when <return> is pressed over this item."))
  (:documentation "Base class for all dashboard items."))

(defgeneric draw-dashboard-item (item point)
  (:documentation "Called to draw the dashboard item.")
  (:method :before ((item dashboard-item) point)
    (dotimes (i (top-margin item))
      (insert-character point #\Newline)))
  (:method :after ((item dashboard-item) point)
    (dotimes (i (bottom-margin item))
      (insert-character point #\Newline))))

(defgeneric insert-splash-image (implementation point file)
  (:documentation "Insert at POINT the image of FILE, centered in the current
window, and return true; or return NIL when IMPLEMENTATION (the frontend)
does not draw images, and the splash shows its text instead.  A frontend
that draws images defines a method.")
  (:method (implementation point file)
    (declare (ignore implementation point file))
    nil))

(define-command dashboard-open-selected-item () ()
  "Execute action on selected dashboard item."
  (let* ((point (current-point))
         (item (text-property-at point :dashboard-item)))
    (when (and item (action item))
      (funcall (action item)))))

(defmethod draw-dashboard-item :around ((item dashboard-item) point)
  "Inserts a :dashboard-item text property in between the starting and ending POINT, useful for tracking."
  (let ((start (copy-point point :temporary)))
    (call-next-method)
    (let ((end (copy-point point :temporary)))
      (put-text-property start end :dashboard-item item)
      (delete-point start)
      (delete-point end))))

(defun button-column (point)
  "The column of the first character of a button on POINT's line, or NIL
if the line has none."
  (with-point ((p point))
    (line-start p)
    (loop :for column :from 0
          :until (end-line-p p)
          :when (text-property-at p 'button:button)
            :return column
          :do (character-offset p 1))))

(defun dashboard-stops (buffer)
  "The rows of BUFFER the keyboard stops on, those with a button, as a list
of (LINE . COLUMN), the button's first character, top to bottom."
  (with-point ((p (buffer-start-point buffer)))
    (loop :for line :from 1
          :for column := (button-column p)
          :when column
            :collect (cons line column)
          :while (line-offset p 1))))

(defun move-to-stop (point stop)
  "Move POINT to STOP, a (LINE . COLUMN) of dashboard-stops."
  (move-to-line point (car stop))
  (move-to-column point (cdr stop)))

(defun next-stop (stops line)
  "The stop of STOPS after LINE, or the first, wrapping around."
  (or (find-if (lambda (stop) (< line (car stop))) stops)
      (first stops)))

(defun previous-stop (stops line)
  "The stop of STOPS before LINE, or the last, wrapping around."
  (or (find-if (lambda (stop) (> line (car stop))) stops :from-end t)
      (alexandria:lastcar stops)))

(define-command dashboard-next-item () ()
  "Move to the dashboard's next item: a recent project or file, a command
or a link."
  (alexandria:when-let ((stop (next-stop (dashboard-stops (current-buffer))
                                         (line-number-at-point (current-point)))))
    (move-to-stop (current-point) stop)))

(define-command dashboard-previous-item () ()
  "Move to the dashboard's previous item."
  (alexandria:when-let ((stop (previous-stop (dashboard-stops (current-buffer))
                                             (line-number-at-point (current-point)))))
    (move-to-stop (current-point) stop)))

(defun dashboard-selected-row (point)
  "What the keyboard is on at POINT in the dashboard: (ITEM) on a command's
or a link's row, (ITEM . PATH) on a recent project's or file's, or NIL off
any item's row."
  (alexandria:when-let ((column (button-column point)))
    (with-point ((p point))
      (line-start p)
      (character-offset p column)
      (alexandria:when-let ((item (text-property-at p :dashboard-item)))
        (let ((path (or (text-property-at p :project-path)
                        (text-property-at p :file-path))))
          (if path (cons item path) (list item)))))))

(defun settle-on-item (point)
  "Leave POINT on a dashboard item's row: where it is if it is on one, or
else on the next."
  (unless (button-column point)
    (alexandria:when-let ((stop (next-stop (dashboard-stops (point-buffer point))
                                           (line-number-at-point point))))
      (move-to-stop point stop))))

(define-major-mode dashboard-mode ()
    (:name "Dashboard"
     :keymap *dashboard-mode-keymap*))

(defun create-dashboard-buffer ()
  "Creates the dashboard buffer."
  (or (get-buffer *dashboard-buffer-name*)
      (make-buffer *dashboard-buffer-name*
                   :enable-undo-p nil
                   :read-only-p t)))

(defun redraw-dashboard ()
  "Redraws the dashboard, clearing and redrawing all content while attempting to maintain point position."
  (let* ((buffer (create-dashboard-buffer))
         (old-line (line-number-at-point (buffer-point buffer)))
         (old-column (point-column (buffer-point buffer)))
         (window (or (first (get-buffer-windows (get-buffer *dashboard-buffer-name*)))
                     (current-window))))
    (assert (not (deleted-window-p window)))
    (with-current-window window
      (with-buffer-read-only buffer nil
        (erase-buffer buffer)
        (let ((point (buffer-point buffer)))
          (dolist (item *dashboard-layout*)
            (draw-dashboard-item item point)))
        (change-buffer-mode buffer 'dashboard-mode)
        ;; Show the Lem version in the modeline for the dashboard buffer only
        (setf (variable-value 'modeline-format :buffer buffer)
              '("  " modeline-write-info modeline-name
                (modeline-posline nil :right)
                (modeline-position nil :right)
                (modeline-minor-modes nil :right)
                (modeline-major-mode nil :right)
                (modeline-version nil :right)))
        (move-to-line (buffer-point buffer) old-line)
        (move-to-column (buffer-point buffer) old-column)
        (settle-on-item (buffer-point buffer))))))

(define-command open-dashboard () ()
  "Opens the dashboard if it doesn't exist, or switches to it if it does."
  (when (and *dashboard-enable*
             (not (and *open-dashboard-function* (funcall *open-dashboard-function*))))
    (if (get-buffer *dashboard-buffer-name*)
        (switch-to-buffer (get-buffer *dashboard-buffer-name*))
        (progn
          (redraw-dashboard)
          (switch-to-buffer (get-buffer *dashboard-buffer-name*))))))

(defun set-dashboard (dashboard-items)
  "Sets the new dashboard layout to DASHBOARD-ITEMS list and applies new keymap."
  (when dashboard-items
    (setf *dashboard-layout* dashboard-items)
    (when (get-buffer *dashboard-buffer-name*)
      (redraw-dashboard))))

(defun refresh-dashboard ()
  "Redraw the dashboard if it has a buffer, for what it shows has changed
(an image of its splash that a frontend has loaded)."
  (when (get-buffer *dashboard-buffer-name*)
    (redraw-dashboard)))

(defun handle-resize (window)
  "Handle resizing; in this case, redraw the dashboard to keep it centered."
  (declare (ignore window))
  (refresh-dashboard))

(defun handle-show-buffer (window)
  (when (eq (window-buffer window) (get-buffer *dashboard-buffer-name*))
    (redraw-dashboard)))

(define-key *dashboard-mode-keymap* "n" 'dashboard-next-item)
(define-key *dashboard-mode-keymap* "p" 'dashboard-previous-item)
(define-key *dashboard-mode-keymap* "j" 'dashboard-next-item)
(define-key *dashboard-mode-keymap* "k" 'dashboard-previous-item)
(define-key *dashboard-mode-keymap* "Down" 'dashboard-next-item)
(define-key *dashboard-mode-keymap* "Up" 'dashboard-previous-item)
(define-key *dashboard-mode-keymap* "Tab" 'dashboard-next-item)
(define-key *dashboard-mode-keymap* "Shift-Tab" 'dashboard-previous-item)
(define-key *dashboard-mode-keymap* "Return" 'dashboard-open-selected-item)

(setf lem:*splash-function* #'open-dashboard)
(add-hook *window-size-change-functions* 'handle-resize)
(add-hook *window-show-buffer-functions* 'handle-show-buffer)
