(defpackage :lem-sdl3/ui-tabbar
  (:use :cl)
  (:local-nicknames (:display :lem-sdl3/display)
                    (:git :lem-sdl3/ui-git)
                    (:theme :lem-sdl3/ui-theme)
                    (:tooltip :lem-sdl3/ui-tooltip)
                    (:ui :lem-sdl3/ui-layout)
                    (:ui-surface :lem-sdl3/ui-surface))
  (:export :*show-tabs*
           :pane-tabs
           :note-pane
           :tab-row
           :tab-tooltip
           :first-tab-shown
           :scroll-tabs
           :close-tab
           :pane-go-back
           :pane-go-forward
           :sdl3-toggle-tabbar
           :sdl3-go-back
           :sdl3-go-forward)
  (:documentation "Each pane's tabs, after Zed's: a pane (a window of the
frame's window tree) has a tab for each file opened in it, in the order it
was opened there, with its icon, its name coloured by its Git status and a
close button, the tab it shows joined to the editor below it; and back and
forward buttons for its own navigation history, the buffers it showed and
the jumps made in it.  A new split starts with the tab it was split from.
Closing a tab closes it in its pane; the buffer is killed once no pane has
a tab for it.  The rows are drawn in each pane's header (see
lem-sdl3/ui-panes)."))
(in-package :lem-sdl3/ui-tabbar)

(defvar *show-tabs* t
  "True to show each pane's tabs in its header.")

(defparameter *history-limit* 100
  "How many places a pane's back and forward lists keep.")

(defparameter *back-icon* #xf060 "Font Awesome's arrow left.")
(defparameter *forward-icon* #xf061 "Font Awesome's arrow right.")
(defparameter *close-icon* #xf00d "Font Awesome's times.")
(defparameter *file-icon* #xf15b "Font Awesome's file, for files Lem has no icon for.")

;;; A pane's state, kept in its window's parameters

(defstruct pane
  "A pane's tabs, left to right; its navigation history, most recent
first, each place (BUFFER LINE COLUMN); the place it was at when last
noted; and the index of its first tab shown, which the wheel scrolls."
  (opened '())
  (back '())
  (forward '())
  (here nil)
  (first-tab 0))

(defun pane (window)
  "WINDOW's pane state, made the first time."
  (or (lem:window-parameter window 'pane)
      (setf (lem:window-parameter window 'pane) (make-pane))))

(defun tab-worthy-p (buffer)
  "True if BUFFER keeps a tab of its own: it visits a file."
  (and (not (lem:deleted-buffer-p buffer))
       (lem:buffer-filename buffer)))

(defun location (window)
  "Where WINDOW is: its buffer, its cursor's line and column."
  (let ((point (lem:window-point window)))
    (list (lem:window-buffer window) (lem:line-number-at-point point) (lem:point-column point))))

(defun push-place (place list)
  "LIST with PLACE first, unless it is there already, kept to the limit."
  (if (and list (eq (first place) (first (first list))) (eql (second place) (second (first list))))
      list
      (let ((list (cons place list)))
        (if (< *history-limit* (length list)) (subseq list 0 *history-limit*) list))))

(defun note-pane (window)
  "Bring WINDOW's pane up to date with what WINDOW shows: a tab for its
buffer, at the end if it is new there, and the place it left in its back
list if it changed buffers.  Called as each frame is drawn."
  (let* ((pane (pane window))
         (here (location window))
         (before (pane-here pane)))
    (setf (pane-opened pane) (remove-if-not #'tab-worthy-p (pane-opened pane)))
    (when (and (tab-worthy-p (first here)) (not (member (first here) (pane-opened pane))))
      (setf (pane-opened pane) (append (pane-opened pane) (list (first here)))))
    (when (and before
               (not (eq (first before) (first here)))
               (not (lem:deleted-buffer-p (first before))))
      (setf (pane-back pane) (push-place before (pane-back pane))
            (pane-forward pane) '()))
    (setf (pane-here pane) here)
    pane))

(defun pane-tabs (window)
  "The buffers with a tab in WINDOW's pane, left to right: the files opened
there, and WINDOW's buffer last while it shows one with no file."
  (let ((tabs (pane-opened (note-pane window)))
        (buffer (lem:window-buffer window)))
    (if (member buffer tabs) tabs (append tabs (list buffer)))))

(defun note-jump (point)
  "Record POINT, a place jumped from, in the current pane's back list."
  (let ((window (lem:current-window)))
    (when (eq (lem:point-buffer point) (lem:window-buffer window))
      (let ((pane (pane window)))
        (setf (pane-back pane) (push-place (list (lem:point-buffer point)
                                                 (lem:line-number-at-point point)
                                                 (lem:point-column point))
                                           (pane-back pane))
              (pane-forward pane) '())))))

(defun note-switch (buffer)
  "Note the current pane before it shows BUFFER, and give BUFFER a tab
there: a file opened before the pane is next drawn gets one too."
  (let ((window (lem:current-window)))
    (unless (or (lem:floating-window-p window) (lem:header-window-p window))
      (let ((pane (note-pane window)))
        (when (and (tab-worthy-p buffer) (not (member buffer (pane-opened pane))))
          (setf (pane-opened pane) (append (pane-opened pane) (list buffer))))))))

(lem:add-hook lem:*set-location-hook* 'note-jump)
(lem:add-hook lem:*switch-to-buffer-hook* 'note-switch)

;;; Navigation

(defun go-to-place (window place)
  "Show PLACE, (BUFFER LINE COLUMN), in WINDOW, which becomes current."
  (destructuring-bind (buffer line column) place
    (setf (lem:current-window) window)
    (lem:switch-to-buffer buffer)
    (lem:move-to-line (lem:current-point) line)
    (lem:move-to-column (lem:current-point) column)
    ;; Noted already: going there is no new step back.
    (setf (pane-here (pane window)) (location window))))

(defun step-history (window backward)
  "Go to the first live place of WINDOW's pane's back list if BACKWARD,
or of its forward list, keeping where it was in the other.  Return true if
it went."
  (let ((pane (note-pane window)))
    (loop
      (let ((place (if backward (pop (pane-back pane)) (pop (pane-forward pane)))))
        (unless place
          (return nil))
        (unless (lem:deleted-buffer-p (first place))
          (if backward
              (setf (pane-forward pane) (push-place (location window) (pane-forward pane)))
              (setf (pane-back pane) (push-place (location window) (pane-back pane))))
          (go-to-place window place)
          (return t))))))

(defun pane-go-back (window)
  "Go back in WINDOW's pane's history."
  (step-history window t))

(defun pane-go-forward (window)
  "Go forward in WINDOW's pane's history, to where its back button left."
  (step-history window nil))

(lem:define-command sdl3-go-back () ()
  "Go back in the current pane's history, as its back button does."
  (pane-go-back (lem:current-window)))

(lem:define-command sdl3-go-forward () ()
  "Go forward in the current pane's history, as its forward button does."
  (pane-go-forward (lem:current-window)))

(defun run (function)
  (lambda ()
    (funcall function)
    (lem:redraw-display)))

;;; Tabs

(defun switch-to-tab (window buffer)
  "Show BUFFER in WINDOW, which becomes current."
  (setf (lem:current-window) window)
  (unless (eq buffer (lem:current-buffer))
    (lem:switch-to-buffer buffer)))

(defun tab-elsewhere-p (buffer window)
  "True if a pane but WINDOW's has a tab for BUFFER or shows it."
  (some (lambda (other)
          (and (not (eq other window))
               (or (eq buffer (lem:window-buffer other))
                   (member buffer (pane-opened (pane other))))))
        (lem:window-list)))

(defun close-tab (window buffer)
  "Close BUFFER's tab in WINDOW's pane: WINDOW shows the tab next to it, or
closes if it has none and is not the only pane.  BUFFER is killed once no
pane has a tab for it, after asking if it is modified."
  (let* ((pane (pane window))
         (tabs (pane-tabs window))
         (others (remove buffer tabs))
         (position (or (position buffer tabs) 0))
         (kill (not (tab-elsewhere-p buffer window))))
    (when (or (not kill)
              (not (lem:buffer-modified-p buffer))
              (lem:prompt-for-y-or-n-p (format nil "~A is modified; close it anyway?"
                                               (lem:buffer-name buffer))))
      (when (eq buffer (lem:window-buffer window))
        (cond (others
               (switch-to-tab window (nth (min position (1- (length others))) others)))
              ((rest (lem:window-list))
               (lem:delete-window window))))
      ;; After switching away: the switch notes the buffer the pane showed.
      (setf (pane-opened pane) (remove buffer (pane-opened pane)))
      (when kill
        (lem:kill-buffer buffer)))))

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

(defun tab (surface window buffer colors scale active focused)
  "BUFFER's tab in WINDOW's pane: the icon, the name and a close button,
which shows a dot while BUFFER is modified, until the pointer is on the
tab.  The ACTIVE tab, the one WINDOW shows, is joined to the editor; its
name is brightest in the FOCUSED pane, the current window's."
  (let* ((id (list :tab window buffer))
         (close-id (list :close window buffer))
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
                   :on-click (run (lambda () (switch-to-tab window buffer)))
                   :children
                   (list (file-icon buffer colors)
                         (ui:text-element (lem:buffer-name buffer)
                                          :color (status-color buffer colors
                                                               (theme:color colors (if (and active focused)
                                                                                       :text
                                                                                       :muted))))
                         (ui:element
                          :id close-id :width (* 16 scale) :height (* 16 scale)
                          :radius (* 4 scale) :align-x :center :align-y :center
                          :background (when (ui-surface:hovered-p surface close-id)
                                        (theme:color colors :active))
                          :on-click (run (lambda () (close-tab window buffer)))
                          :children
                          (list (cond ((or hovered active)
                                       (theme:icon-text *close-icon* (theme:color colors :muted)))
                                      ((lem:buffer-modified-p buffer)
                                       (ui:text-element "●" :color (theme:color colors :muted))))))))
                  ;; The pane's tab has no rule under it: it is part of the editor.
                  (if active
                      (ui:element :width :grow :height scale)
                      (theme:hairline colors scale))))
           (theme:hairline colors scale :direction :vertical)))))

(defun tab-tooltip (id)
  "The tooltip of a tab row's element ID, as values, or NIL."
  (when (consp id)
    (case (first id)
      (:back (values "Go Back" (tooltip:command-keys 'sdl3-go-back)))
      (:forward (values "Go Forward" (tooltip:command-keys 'sdl3-go-forward)))
      (:close (values "Close Tab"))
      (:tab (let ((buffer (third id)))
              (values (or (and (lem:buffer-filename buffer)
                               (namestring (lem:buffer-filename buffer)))
                          (lem:buffer-name buffer))))))))

(defun scroll-tabs (window step)
  "Scroll WINDOW's pane's tabs by STEP tabs."
  (let ((pane (pane window)))
    (setf (pane-first-tab pane)
          (max 0 (min (1- (length (pane-tabs window))) (+ (pane-first-tab pane) step))))))

(defun navigation-width (scale)
  "The width in pixels of the back and forward buttons' part of a tab row."
  (+ (* 2 6 scale) (* 2 24 scale) (* 2 scale) scale))

(defun tab-width (name-width scale)
  "The width in pixels of a tab whose name is NAME-WIDTH pixels wide: its
padding, icon, gaps, close button and rule (see tab)."
  (+ name-width (* (+ 12 6 18 6 6 16 1) scale)))

(defun first-tab-shown (first widths active room)
  "The index of the first tab to show, from FIRST, so that the ACTIVE tab
(an index, or NIL) is whole in ROOM pixels, the tabs being WIDTHS pixels
wide: no later than the active tab, and late enough for it to end in the
room, if it fits at all."
  (let ((first (min first (or active first) (max 0 (1- (length widths))))))
    (if active
        (loop :while (and (< first active)
                          (< room (reduce #'+ widths :start first :end (1+ active))))
              :do (incf first)
              :finally (return first))
        first)))

(defun tab-row (surface window colors scale width height measure)
  "WINDOW's pane's tab row, WIDTH by HEIGHT pixels: its back and forward
buttons, then its tabs from the first one scrolled to, so that the one it
shows is whole, then room, each over a rule but the tab it shows.  MEASURE
gives a name's width in pixels."
  (let* ((buffer (lem:window-buffer window))
         (buffers (pane-tabs window))
         (pane (pane window))
         (focused (eq window (lem:current-window))))
    (setf (pane-first-tab pane)
          (first-tab-shown (pane-first-tab pane)
                           (mapcar (lambda (tab-buffer)
                                     (tab-width (funcall measure (lem:buffer-name tab-buffer)) scale))
                                   buffers)
                           (position buffer buffers)
                           (- width (navigation-width scale))))
    (flet ((with-rule (element &key (width :fit))
             (ui:element :direction :column :width width :height :grow
                         :children (list element (theme:hairline colors scale)))))
      (ui:element
       :width :grow :height height :background (theme:color colors :surface)
       :children
       (list (with-rule
                 (ui:element :height :grow :align-y :center :gap (* 2 scale)
                             :padding (list 0 (* 6 scale))
                             :children
                             (list (theme:icon-button surface (list :back window) colors *back-icon* 24 scale
                                                      :on-click (run (lambda () (pane-go-back window))))
                                   (theme:icon-button surface (list :forward window) colors *forward-icon*
                                                      24 scale
                                                      :on-click (run (lambda () (pane-go-forward window)))))))
             (theme:hairline colors scale :direction :vertical)
             (ui:element :height :grow :clip t
                         :children (loop :for tab-buffer :in (nthcdr (pane-first-tab pane) buffers)
                                         :collect (tab surface window tab-buffer colors scale
                                                       (eq tab-buffer buffer) focused)))
             (with-rule (ui:element :width :grow :height :grow) :width :grow))))))

(defun show-frame-tabs (shown)
  "Show frame-multiplexer's tab bar even with one frame when SHOWN; with
the panes' tabs, it would show the one frame's buffer again, so it shows
only once there are more."
  (setf (lem:variable-value 'lem/frame-multiplexer:frame-multiplexer-hide-single-frame
                            :global)
        (not shown)))

(lem:define-command sdl3-toggle-tabbar () ()
  "Show or hide the tabs in the SDL3 frontend's pane headers."
  (setf *show-tabs* (not *show-tabs*))
  (show-frame-tabs (not *show-tabs*))
  (lem:redraw-display))

(lem:add-hook lem:*after-init-hook*
              (lambda ()
                (setf *show-tabs* (and (lem:config :sdl3-tabbar t) t))
                (when (display:current-display)
                  (show-frame-tabs (not *show-tabs*)))))
