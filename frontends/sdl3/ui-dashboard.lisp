(defpackage :lem-sdl3/ui-dashboard
  (:use :cl)
  (:local-nicknames (:chrome :lem-sdl3/chrome)
                    (:dashboard :lem-dashboard)
                    (:display :lem-sdl3/display)
                    (:theme :lem-sdl3/ui-theme)
                    (:ui :lem-sdl3/ui-layout)
                    (:ui-surface :lem-sdl3/ui-surface)
                    (:view :lem-sdl3/view))
  (:export :*chrome-dashboard*
           :dashboard-blocks
           :block-height
           :content-top
           :sdl3-toggle-chrome-dashboard)
  (:documentation "Lem's dashboard drawn as chrome, after Zed's welcome
page: over each window showing the dashboard, a centered column with the
dashboard's own items (see lem-dashboard:*dashboard-layout*), the recent
projects and files and the commands and links under headings, each a row
that lights up under the pointer, with its key at the right.  The row the
keyboard is on in the dashboard's buffer is the selected one, so the
dashboard's keys work as before; a click runs a row as Return does.  A
layout with an item the chrome does not know is left to the text
dashboard."))
(in-package :lem-sdl3/ui-dashboard)

(defvar *chrome-dashboard* t
  "True to draw the dashboard as chrome.")

(defvar *dashboard-surface* nil
  "The dashboard's overlay while it is registered.")

(defvar *window-states* '()
  "For each window the dashboard was drawn in last frame, (WINDOW SCROLL
SELECTED RECT): how far its content is scrolled, in pixels, the row that
was selected, and its rectangle (X Y WIDTH HEIGHT).")

(defparameter *dashboard-order* 55
  "The overlay's order: over the gutter (40), indent guides (45) and
scrollbars (50), under the floating windows (60).")

(defparameter *column-width* 560
  "The widest the dashboard's column gets, in points.")

(defparameter *folder-icon* #xf07b "Font Awesome's folder.")
(defparameter *file-icon* #xf15b "Font Awesome's file.")
(defparameter *command-icon* #xf0e7 "Font Awesome's bolt, for a command.")
(defparameter *link-icon* #xf0c1 "Font Awesome's link.")

;;; The blocks: what the dashboard shows, top to bottom, without Lem's state

(defun splash-lines (string)
  "STRING's lines, without the blank ones it starts and ends with."
  (let ((lines (uiop:split-string string :separator '(#\Newline))))
    (flet ((blank-p (line) (string= "" (string-trim " " line))))
      (let ((start (position-if-not #'blank-p lines))
            (end (position-if-not #'blank-p lines :from-end t)))
        (if start (subseq lines start (1+ end)) '())))))

(defun abbreviate-path (path)
  "PATH, with the home directory written ~."
  (let ((home (namestring (user-homedir-pathname)))
        (path (namestring path)))
    (if (and (< (length home) (length path)) (string= home path :end2 (length home)))
        (concatenate 'string "~/" (subseq path (length home)))
        path)))

(defun item-row (item kind)
  "The row of a command or link ITEM (KIND :COMMAND or :LINK)."
  (multiple-value-bind (prefix text suffix) (dashboard:split-display-text (dashboard:display-text item))
    ;; Symbols before the words, such as a ⚒, are the row's icon if they
    ;; are Lem's icons, and are dropped if not: the chrome's font may not
    ;; have them.
    (let* ((start (or (position-if #'alphanumericp text) 0))
           (label (subseq text start))
           (icon (find-if (lambda (char)
                            (lem/common/character/icon:icon-code-p (char-code char)))
                          (concatenate 'string prefix (subseq text 0 start)))))
      (list :row
            :key (list item)
            :kind kind
            :icon (if icon (list :lem-icon (char-code icon)) (if (eq kind :link) *link-icon* *command-icon*))
            :label label
            :hint (string-trim " ()" suffix)))))

(defun entry-rows (item entries kind)
  "The rows of a recent projects or files ITEM listing ENTRIES."
  (mapcar (lambda (path)
            (list :row
                  :key (cons item path)
                  :kind kind
                  :icon (if (eq kind :project) *folder-icon* *file-icon*)
                  :label (abbreviate-path path)
                  :hint nil))
          entries))

(defun dashboard-blocks (layout entries)
  "The blocks the dashboard of LAYOUT, a list of dashboard items, shows, top
to bottom, or NIL if it has an item the chrome does not know.  ENTRIES is
called with a recent projects or files item and returns the paths it lists.
A block is (:SPLASH LINES), (:TEXT STRING), (:HEADING TITLE HINT), (:EMPTY
STRING), (:SPACE SIZE), with SIZE in rows, or a row: (:ROW :KEY KEY :KIND
KIND :ICON ICON :LABEL LABEL :HINT HINT), KEY being what
dashboard-selected-row gives for it."
  (let ((blocks '())
        (group nil))
    (flet ((add (&rest new) (setf blocks (revappend new blocks)))
           (start-group (kind title)
             (unless (eq group kind)
               (setf group kind)
               (setf blocks (revappend (list '(:space 0.75) (list :heading title nil)) blocks)))))
      (dolist (item layout)
        (typecase item
          (dashboard:dashboard-splash
           (setf group nil)
           (add (list :splash (splash-lines (or (dashboard:selected-splash item)
                                                (first (dashboard:splash-texts item)))))
                '(:space 0.5)))
          (dashboard:dashboard-working-dir
           (setf group nil)
           (add (list :text (abbreviate-path (lem:buffer-directory)))))
          (dashboard:dashboard-recent-projects
           (setf group nil)
           (add '(:space 0.75) '(:heading "Recent Projects" "r"))
           (let ((paths (funcall entries item)))
             (if paths
                 (setf blocks (revappend (entry-rows item paths :project) blocks))
                 (add '(:empty "No recent projects")))))
          (dashboard:dashboard-recent-files
           (setf group nil)
           (add '(:space 0.75) '(:heading "Recent Files" "f"))
           (let ((paths (funcall entries item)))
             (if paths
                 (setf blocks (revappend (entry-rows item paths :file) blocks))
                 (add '(:empty "No recent files")))))
          (dashboard:dashboard-command
           (start-group :command "Get Started")
           (add (item-row item :command)))
          (dashboard:dashboard-url
           (start-group :link "Links")
           (add (item-row item :link)))
          (dashboard:dashboard-footer-message
           (setf group nil)
           (add '(:space 1.5)
                (list :text (or (dashboard:selected-message item)
                                (first (dashboard:messages item))))))
          (t (return-from dashboard-blocks nil)))))
    (nreverse blocks)))

(defun block-height (block char-height)
  "BLOCK's height in pixels, for rows CHAR-HEIGHT pixels high."
  (ecase (first block)
    (:splash (* char-height (max 1 (length (second block)))))
    ((:text :empty) char-height)
    (:heading (round (* char-height 1.4)))
    (:row (round (* char-height 1.6)))
    (:space (round (* char-height (second block))))))

(defun content-top (heights selected-index window-height scroll)
  "Where the content's top goes, in pixels from the window's top, for blocks
of HEIGHTS in a window WINDOW-HEIGHT pixels high, scrolled SCROLL pixels,
and the scroll that keeps the block at SELECTED-INDEX (or NIL) in view, as
values.  Content that fits is centered, a little above the middle."
  (let ((total (reduce #'+ heights)))
    (if (<= total window-height)
        (values (floor (- window-height total) 3) 0)
        (let ((scroll (max 0 (min scroll (- total window-height)))))
          (when selected-index
            (let* ((top (reduce #'+ heights :end selected-index))
                   (bottom (+ top (nth selected-index heights))))
              (cond ((< top scroll) (setf scroll top))
                    ((< (+ scroll window-height) bottom) (setf scroll (- bottom window-height))))))
          (values (- scroll) scroll)))))

;;; Elements

(defun fit-label (label width measure)
  "LABEL, cut from the left behind an ellipsis to fit WIDTH pixels as
MEASURE (a function of a string returning its width) measures it, as a
path's end is the part that tells it apart."
  (if (<= (funcall measure label) width)
      label
      (loop :for start :from 1 :below (length label)
            :for cut := (concatenate 'string "…" (subseq label start))
            :when (<= (funcall measure cut) width)
              :return cut
            :finally (return "…"))))

(defun icon-element (icon color)
  (if (consp icon)
      (ui:text-element (string (code-char (second icon))) :font icon :color color)
      (theme:icon-text icon color)))

(defun key-cap (hint colors scale)
  "A key's hint, as a small outlined cap."
  (ui:element :padding (list 0 (* 6 scale)) :radius (* 4 scale)
              :border-color (theme:color colors :border) :border-width scale
              :children (list (ui:text-element hint :font :mono
                                                    :color (theme:color colors :muted)))))

(defun row-element (surface block window colors scale height visible selected label-width measure)
  "A row's ghost button: icon, label and key hint, its label fit to
LABEL-WIDTH pixels by MEASURE (see fit-label).  Only a VISIBLE row has an
id, so that the mouse finds no row scrolled out of the window."
  (destructuring-bind (&key key icon label hint &allow-other-keys) (rest block)
    (let ((id (and visible (list :row window key))))
      (theme:ghost-button
       surface id colors
       (list (ui:element :width (* 22 scale) :align-x :center
                         :children (list (icon-element icon (theme:color colors (if selected :accent :muted)))))
             (ui:element :width :grow
                         :children (list (ui:text-element (fit-label label label-width measure)
                                                          :color (theme:color colors :text))))
             (and hint (plusp (length hint)) (key-cap hint colors scale)))
       :width :grow :height height :padding (list 0 (* 10 scale)) :selected selected
       :on-click (and id (lambda () (run-row window key)))))))

(defun heading-element (block colors scale height)
  (destructuring-bind (title hint) (rest block)
    (ui:element :width :grow :height height :align-y :center :gap (* 8 scale)
                :padding (list 0 (* 10 scale))
                :children (list (ui:text-element (string-upcase title)
                                                 :color (theme:color colors :faint))
                                (ui:element :width :grow :height scale
                                            :background (theme:color colors :border))
                                (and hint (ui:text-element hint :font :mono
                                                                :color (theme:color colors :faint)))))))

(defun block-element (surface block window colors scale height visible selected label-width measure)
  (ecase (first block)
    (:splash
     (ui:element :width :grow :height height :align-x :center
                 :children (list (ui:element :direction :column
                                             :children (mapcar (lambda (line)
                                                                 (ui:element
                                                                  :height (floor height (length (second block)))
                                                                  :align-y :center
                                                                  :children (list (ui:text-element
                                                                                   (if (string= line "") " " line)
                                                                                   :font :mono
                                                                                   :color (theme:color colors :accent)))))
                                                               (second block))))))
    (:text
     (ui:element :width :grow :height height :align-x :center :align-y :center
                 :children (list (ui:text-element (second block) :color (theme:color colors :muted)))))
    (:empty
     (ui:element :width :grow :height height :align-y :center :padding (list 0 (* 42 scale))
                 :children (list (ui:text-element (second block) :color (theme:color colors :faint)))))
    (:heading (heading-element block colors scale height))
    (:row (row-element surface block window colors scale height visible selected label-width measure))
    (:space (ui:element :height height))))

;;; The overlay

(defclass dashboard-surface (ui-surface:ui-surface) ()
  (:default-initargs :side :overlay :order *dashboard-order*
                     :build 'build-dashboard)
  (:documentation "Draws the dashboard over each window that shows it."))

(defun dashboard-windows ()
  "The windows showing the dashboard's buffer."
  (alexandria:when-let ((buffer (lem:get-buffer dashboard:*dashboard-buffer-name*)))
    (remove-if-not (lambda (window) (eq buffer (lem:window-buffer window)))
                   (lem:window-list))))

(defun window-state (window)
  (assoc window *window-states*))

(defun window-element (surface window display colors scale blocks)
  "WINDOW's dashboard, floating over its rectangle on DISPLAY, and its new
state (see *window-states*)."
  (multiple-value-bind (x y width height) (view:view-pixel-rect (lem:window-view window) display)
    (let* ((char-height (display:display-char-height display))
           (selected (dashboard:dashboard-selected-row (lem:window-point window)))
           (state (window-state window))
           (heights (mapcar (lambda (block) (block-height block char-height)) blocks))
           (index (position-if (lambda (block)
                                 (and (eq :row (first block)) (equal selected (getf (rest block) :key))))
                               blocks)))
      (multiple-value-bind (top scroll)
          (content-top heights
                       ;; Keep the selection in view only when it moved.
                       (and (not (equal selected (third state))) index)
                       height (or (second state) 0))
        (let* ((column-width (min (- width (* 32 scale)) (* *column-width* scale)))
               ;; The row's padding, icon, gaps and a key cap's room.
               (label-width (- column-width (* (+ 20 22 10 40) scale)))
               (measure (let ((measure (lem-sdl3/ui-render:display-measure-function display)))
                          (lambda (string) (values (funcall measure string :ui))))))
        (values
         (ui:element
          :floating (list :attach :top-left :offset-x x :offset-y y)
          :width width :height height :clip t :align-x :center
          :padding (list top 0 0 0)
          :background (theme:color colors :editor)
          :children
          (list (ui:element
                 :direction :column
                 :width column-width
                 :children (loop :for block :in blocks
                                 :for block-height :in heights
                                 :for block-top := top :then (+ block-top previous)
                                 :for previous := block-height
                                 :collect (block-element surface block window colors scale block-height
                                                         (and (<= 0 block-top)
                                                              (<= (+ block-top block-height) height))
                                                         (and index (eq block (nth index blocks)))
                                                         label-width measure)))))
         (list window scroll selected (list x y width height))))))))

(defun build-dashboard (surface width height scale)
  (declare (ignore width height))
  (let ((display (display:current-display))
        (windows (and *chrome-dashboard* (dashboard-windows)))
        (states '())
        (children '()))
    (when (and display windows)
      (alexandria:when-let ((blocks (dashboard-blocks dashboard:*dashboard-layout*
                                                      #'dashboard:dashboard-item-shown-entries)))
        (let ((colors (theme:theme-colors display)))
          (dolist (window windows)
            (multiple-value-bind (element state)
                (window-element surface window display colors scale blocks)
              (push element children)
              (push state states))))))
    (setf *window-states* states)
    (ui:element :width :grow :height :grow :children (nreverse children))))

(defun window-at (x y)
  "The window the dashboard was drawn in under X, Y pixels, or NIL."
  (car (find-if (lambda (state)
                  (destructuring-bind (rx ry rw rh) (fourth state)
                    (and (<= rx x) (< x (+ rx rw)) (<= ry y) (< y (+ ry rh)))))
                *window-states*)))

(defmethod chrome:surface-hit-p ((surface dashboard-surface) x y)
  (and (window-at x y) t))

(defmethod chrome:surface-mouse-event :after ((surface dashboard-surface) kind x y button)
  (when (and (eq kind :wheel) (numberp button))
    (alexandria:when-let* ((window (window-at x y))
                           (state (window-state window)))
      (let ((char-height (alexandria:if-let ((display (display:current-display)))
                           (display:display-char-height display)
                           16)))
        (setf (second state) (max 0 (- (second state) (* 3 char-height button))))
        (lem:redraw-display)))))

(defun move-to-row (point key)
  "Move POINT to the dashboard's row KEY (see dashboard-selected-row)."
  (lem:with-point ((p point))
    (lem:buffer-start p)
    (loop
      (when (equal key (dashboard:dashboard-selected-row p))
        (lem:move-point point p)
        (return t))
      (unless (lem:line-offset p 1)
        (return nil)))))

(defun run-row (window key)
  "Run the dashboard's row KEY in WINDOW, as Return on it does."
  (unless (lem:deleted-window-p window)
    (setf (lem:current-window) window)
    (when (move-to-row (lem:current-point) key)
      (dashboard:dashboard-open-selected-item))))

(defun show-dashboard-surface ()
  "Draw the dashboard as chrome."
  (unless *dashboard-surface*
    (setf *dashboard-surface* (make-instance 'dashboard-surface))
    (chrome:register-surface *dashboard-surface*)))

(lem:define-command sdl3-toggle-chrome-dashboard () ()
  "Switch the dashboard between the chrome's welcome page and its text."
  (setf *chrome-dashboard* (not *chrome-dashboard*))
  (lem:redraw-display :force t))

(lem:add-hook lem:*after-init-hook*
              (lambda ()
                (unless (lem:config :sdl3-dashboard t)
                  (setf *chrome-dashboard* nil))
                (when (display:current-display)
                  (show-dashboard-surface))))
