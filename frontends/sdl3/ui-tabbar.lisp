(defpackage :lem-sdl3/ui-tabbar
  (:use :cl)
  (:local-nicknames (:chrome :lem-sdl3/chrome)
                    (:display :lem-sdl3/display)
                    (:git :lem-sdl3/ui-git)
                    (:theme :lem-sdl3/ui-theme)
                    (:tooltip :lem-sdl3/ui-tooltip)
                    (:ui :lem-sdl3/ui-layout)
                    (:ui-surface :lem-sdl3/ui-surface))
  (:export :show-tabbar
           :hide-tabbar
           :tabbar-shown-p
           :tab-buffers
           :sdl3-toggle-tabbar
           :sdl3-go-forward)
  (:documentation "A tab bar along the top of the SDL3 window, after Zed's:
a tab for each open file, with its icon, its name coloured by its Git
status and a close button, the current buffer's tab joined to the editor
below it, and back and forward buttons for the navigation history."))
(in-package :lem-sdl3/ui-tabbar)

(defvar *tabbar* nil
  "The tab bar's surface while it is shown, or NIL.")

(defparameter *tabbar-height* 34
  "The tab bar's height in window coordinates (points on macOS).")

(defvar *tab-order* '()
  "The buffers with a tab, in the order they got one: buffers keep their
place however Lem reorders its buffer list.")

(defvar *forward-locations* '()
  "Where sdl3-go-forward goes back to, most recent first, as (BUFFER LINE
COLUMN): each place the back button left.")

(defparameter *back-icon* #xf060 "Font Awesome's arrow left.")
(defparameter *forward-icon* #xf061 "Font Awesome's arrow right.")
(defparameter *close-icon* #xf00d "Font Awesome's times.")
(defparameter *file-icon* #xf15b "Font Awesome's file, for files Lem has no icon for.")

(defclass tabbar (tooltip:tooltip-surface)
  ((first-tab :initform 0
              :accessor tabbar-first-tab
              :documentation "The index of the leftmost tab shown: the wheel
scrolls the tabs when they do not fit."))
  (:default-initargs :side :top :inner t :order -20)
  (:documentation "The tab bar's surface."))

(defun tab-worthy-p (buffer)
  "True if BUFFER gets a tab of its own: it visits a file."
  (and (not (lem:deleted-buffer-p buffer))
       (lem:buffer-filename buffer)))

(defun tab-buffers (&optional (current (lem:current-buffer)))
  "The buffers with a tab, left to right: the files opened, in the order
they were opened, and CURRENT last if it is not one of them, while it is
current."
  (setf *tab-order*
        (append (remove-if-not #'tab-worthy-p *tab-order*)
                (remove-if (lambda (buffer)
                             (or (not (tab-worthy-p buffer)) (member buffer *tab-order*)))
                           ;; Lem lists the newest buffer first.
                           (reverse (lem:buffer-list)))))
  (if (member current *tab-order*)
      *tab-order*
      (append *tab-order* (list current))))

;;; Navigation

(defun location-here ()
  (let ((point (lem:current-point)))
    (list (lem:current-buffer) (lem:line-number-at-point point) (lem:point-column point))))

(defun go-back ()
  "Go back with go-back-global, remembering where for sdl3-go-forward."
  (let ((here (location-here)))
    (lem:call-command 'lem/go-back:go-back-global nil)
    (unless (equal here (location-here))
      (push here *forward-locations*))))

(lem:define-command sdl3-go-forward () ()
  "Go back to where the tab bar's back button last left."
  (loop :for (buffer line column) := (pop *forward-locations*)
        :while buffer
        :unless (lem:deleted-buffer-p buffer)
          :do (lem:switch-to-buffer buffer)
              (lem:move-to-line (lem:current-point) line)
              (lem:move-to-column (lem:current-point) column)
              (return)))

(defun run (function)
  (lambda ()
    (funcall function)
    (lem:redraw-display)))

;;; Tabs

(defun switch-to-tab (buffer)
  "Show BUFFER in the current window, recording where the cursor was for the
back button, as a jump does."
  (unless (eq buffer (lem:current-buffer))
    (lem:run-hooks lem:*set-location-hook* (lem:current-point))
    (lem:switch-to-buffer buffer)))

(defun close-tab (buffer)
  "Close BUFFER's tab by killing it, asking first if it is modified."
  (when (or (not (lem:buffer-modified-p buffer))
            (lem:prompt-for-y-or-n-p (format nil "~A is modified; close it anyway?"
                                             (lem:buffer-name buffer))))
    (lem:kill-buffer buffer)))

(defun file-icon (buffer colors)
  "BUFFER's file icon, as Lem's directory listings show it, as an element."
  (let* ((type (and (lem:buffer-filename buffer) (pathname-type (lem:buffer-filename buffer))))
         (icon (and type (lem:icon-string-by-ext type))))
    (if icon
        (ui:text-element icon :font (list :lem-icon (char-code (char icon 0)))
                              :color (theme:color colors :muted))
        (theme:icon-text *file-icon* (theme:color colors :faint)))))

(defun status-color (buffer colors default)
  "The colour of BUFFER's name: its Git status's, or DEFAULT."
  (case (and (lem:buffer-filename buffer) (git:file-status (lem:buffer-filename buffer)))
    ((:added :untracked) (theme:color colors :added))
    ((:modified :renamed) (theme:color colors :modified))
    ((:deleted :conflict) (theme:color colors :deleted))
    (t default)))

(defun tab (surface buffer colors scale active)
  "BUFFER's tab: the icon, the name and a close button, which shows a dot
while BUFFER is modified, until the pointer is on the tab."
  (let* ((id (list :tab buffer))
         (close-id (list :close buffer))
         (hovered (or (ui-surface:hovered-p surface id) (ui-surface:hovered-p surface close-id))))
    (ui:element
     :height :grow
     :children
     (list (ui:element
            :direction :column :height :grow
            :background (cond (active (theme:color colors :editor))
                              (hovered (theme:color colors :hover)))
            :children
            (list (ui:element
                   :id id :height :grow :align-y :center :gap (* 6 scale)
                   :padding (list 0 (* 6 scale) 0 (* 12 scale))
                   :on-click (run (lambda () (switch-to-tab buffer)))
                   :children
                   (list (file-icon buffer colors)
                         (ui:text-element (lem:buffer-name buffer)
                                          :color (status-color buffer colors
                                                               (theme:color colors (if active :text :muted))))
                         (ui:element
                          :id close-id :width (* 16 scale) :height (* 16 scale)
                          :radius (* 4 scale) :align-x :center :align-y :center
                          :background (when (ui-surface:hovered-p surface close-id)
                                        (theme:color colors :active))
                          :on-click (run (lambda () (close-tab buffer)))
                          :children
                          (list (cond ((or hovered active)
                                       (theme:icon-text *close-icon* (theme:color colors :muted)))
                                      ((lem:buffer-modified-p buffer)
                                       (ui:text-element "●" :color (theme:color colors :muted))))))))
                  ;; The current tab has no rule under it: it is part of the editor.
                  (if active
                      (ui:element :width :grow :height scale)
                      (theme:hairline colors scale))))
           (theme:hairline colors scale :direction :vertical)))))

(defmethod tooltip:element-tooltip ((tabbar tabbar) id)
  (cond ((eq id :back) (values "Go Back" (tooltip:command-keys 'lem/go-back:go-back-global)))
        ((eq id :forward) (values "Go Forward" (tooltip:command-keys 'sdl3-go-forward)))
        ((and (consp id) (eq (first id) :close)) (values "Close Tab"))
        ((and (consp id) (eq (first id) :tab))
         (let ((buffer (second id)))
           (values (or (and (lem:buffer-filename buffer)
                            (namestring (lem:buffer-filename buffer)))
                       (lem:buffer-name buffer)))))))

(defmethod chrome:surface-mouse-event :after ((tabbar tabbar) kind x y button)
  (declare (ignore x y))
  (when (and (eq kind :wheel) (numberp button) (not (zerop button)))
    (setf (tabbar-first-tab tabbar)
          (max 0 (min (1- (length (tab-buffers)))
                      (+ (tabbar-first-tab tabbar) (if (plusp button) -1 1)))))
    (lem:send-event #'lem:redraw-display)))

(defun build-tabbar (surface width height scale)
  "The tab bar's elements: the navigation buttons, then the tabs from the
first one scrolled to, then room, each over a rule but the current tab."
  (declare (ignore width height))
  (let* ((colors (theme:theme-colors (display:current-display)))
         (current (lem:current-buffer))
         (buffers (tab-buffers current)))
    (setf (tabbar-first-tab surface)
          (min (tabbar-first-tab surface)
               (or (position current buffers) 0)
               (max 0 (1- (length buffers)))))
    (flet ((with-rule (element &key (width :fit))
             (ui:element :direction :column :width width :height :grow
                         :children (list element (theme:hairline colors scale)))))
      (ui:element
       :width :grow :height :grow :background (theme:color colors :surface)
       :children
       (list (with-rule
                 (ui:element :height :grow :align-y :center :gap (* 2 scale)
                             :padding (list 0 (* 6 scale))
                             :children
                             (list (theme:icon-button surface :back colors *back-icon* 24 scale
                                                      :on-click (run #'go-back))
                                   (theme:icon-button surface :forward colors *forward-icon* 24 scale
                                                      :on-click (run (lambda ()
                                                                       (lem:call-command
                                                                        'sdl3-go-forward nil)))))))
             (theme:hairline colors scale :direction :vertical)
             (ui:element :height :grow :clip t
                         :children (loop :for buffer :in (nthcdr (tabbar-first-tab surface) buffers)
                                         :collect (tab surface buffer colors scale
                                                       (eq buffer current))))
             (with-rule (ui:element :width :grow :height :grow) :width :grow))))))

(defun tabbar-shown-p ()
  "True if the tab bar is shown."
  (not (null *tabbar*)))

(defun show-tabbar ()
  "Show the tab bar along the top of the window."
  (unless *tabbar*
    (setf *tabbar* (make-instance 'tabbar :size *tabbar-height* :build #'build-tabbar))
    (chrome:register-surface *tabbar*)
    (show-frame-tabs nil)))

(defun show-frame-tabs (shown)
  "Show frame-multiplexer's tab bar even with one frame when SHOWN; with
the tab bar, it would show the one frame's buffer again, so it shows only
once there are more."
  (setf (lem:variable-value 'lem/frame-multiplexer:frame-multiplexer-hide-single-frame
                            :global)
        (not shown)))

(defun hide-tabbar ()
  "Hide the tab bar, giving its room back to the editor."
  (alexandria:when-let ((tabbar *tabbar*))
    (tooltip:forget-surface tabbar)
    (setf *tabbar* nil)
    (chrome:unregister-surface tabbar)
    (show-frame-tabs t)))

(lem:define-command sdl3-toggle-tabbar () ()
  "Show or hide the SDL3 frontend's tab bar."
  (if (tabbar-shown-p)
      (hide-tabbar)
      (show-tabbar)))

(lem:add-hook lem:*after-init-hook*
              (lambda ()
                (when (and (lem:config :sdl3-tabbar t) (display:current-display))
                  (show-tabbar))))
