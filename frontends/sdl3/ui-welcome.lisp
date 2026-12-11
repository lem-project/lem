(defpackage :lem-sdl3/ui-welcome
  (:use :cl)
  (:local-nicknames (:dashboard :lem-dashboard)
                    (:display :lem-sdl3/display)
                    (:event :lem-sdl3/event)
                    (:ffi :lem-sdl3/ffi)
                    (:main :lem-sdl3)
                    (:project :lem-core/commands/project)
                    (:theme :lem-sdl3/ui-theme)
                    (:ui :lem-sdl3/ui-layout)
                    (:ui-render :lem-sdl3/ui-render))
  (:export :*welcome-window*
           :dashboard-blocks
           :block-height
           :content-top
           :build-welcome
           :fit-label
           :next-row
           :sdl3-toggle-welcome-window)
  (:documentation "Lem's dashboard in a window of its own, drawn as Zed
draws its welcome page: a centered column with the dashboard's own items
(see lem-dashboard:*dashboard-layout*), the splash and working directory,
the recent projects and files, the commands under \"Get Started\" and the
links, each under a heading with a hairline, as rows that light up under
the pointer with their key at the right, and the footer's message.  As
in the editor's window, its own title bar is transparent on macOS, the
window controls over a bar of the chrome's colour with the window's title.

The keys are the dashboard's: n/p, j/k, the arrows and Tab/S-Tab move from
row to row, Return or a click runs one, a row's key runs it, r and f go to
the recent projects and files, and Escape closes the window, as its close
button does.  The wheel scrolls it when it does not fit.

At startup it stands in for the editor's window, which is shown once a row
is run (other than a link) or the welcome window is closed; opened later
(M-x open-dashboard), it opens beside the editor.  It is drawn on the main
thread from blocks the editor thread builds (see dashboard-blocks); what it
runs, it sends the editor thread.  A layout with an item of the user's own
kind is left to the text dashboard."))
(in-package :lem-sdl3/ui-welcome)

(defvar *welcome-window* t
  "True to show the dashboard in its own window, NIL in its buffer.")

(defvar *welcome* nil
  "The open welcome window's state (see the welcome structure), or NIL.")

(defparameter *window-title* "Welcome to Lem"
  "The welcome window's title.")

(defparameter *window-width* 640
  "The welcome window's width in points, when it opens.")

(defparameter *window-margin* 48
  "The room above and below the content, in points, when the window opens
as tall as its content.")

(defparameter *column-width* 560
  "The widest the window's column gets, in points.")

(defparameter *folder-icon* #xf07b "Font Awesome's folder.")
(defparameter *file-icon* #xf15b "Font Awesome's file.")
(defparameter *command-icon* #xf0e7 "Font Awesome's bolt, for a command.")
(defparameter *link-icon* #xf0c1 "Font Awesome's link.")

(defstruct welcome
  "An open welcome window: its SDL window and renderer, a display drawing
on it with the editor's fonts, the blocks it shows (see dashboard-blocks)
and what the mouse and keyboard did to it.  Main thread only."
  window
  id
  renderer
  display
  blocks
  (root nil)
  (hovered nil)
  (pressed nil)
  (selected nil)
  (scroll 0)
  (follow-selection t)
  (text-cache (ui-render:make-text-cache)))

;;; The blocks, built on the editor thread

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
    ;; are Lem's icons, and are dropped if not: the window's font may not
    ;; have them.
    (let* ((start (or (position-if #'alphanumericp text) 0))
           (icon (find-if (lambda (char)
                            (lem/common/character/icon:icon-code-p (char-code char)))
                          (concatenate 'string prefix (subseq text 0 start)))))
      (list :row
            :kind kind
            :icon (if icon (list :lem-icon (char-code icon)) (if (eq kind :link) *link-icon* *command-icon*))
            :label (subseq text start)
            :hint (string-trim " ()" suffix)
            :action (if (eq kind :link)
                        (let ((url (dashboard:url item)))
                          (lambda () (lem:open-external-file url)))
                        (let ((command (dashboard:action-command item)))
                          (lambda () (funcall command))))))))

(defun entry-row (path kind)
  "The row of a recent project's or file's PATH (KIND :PROJECT or :FILE)."
  (list :row
        :kind kind
        :icon (if (eq kind :project) *folder-icon* *file-icon*)
        :label (abbreviate-path path)
        :hint nil
        :action (if (eq kind :project)
                    (lambda ()
                      (uiop:with-current-directory (path)
                        (project:project-find-file path)))
                    (lambda () (lem:find-file path)))))

(defun dashboard-blocks (layout entries)
  "The blocks the dashboard of LAYOUT, a list of dashboard items, shows, top
to bottom, or NIL if it has an item of a kind the window cannot show.
ENTRIES is called with a recent projects or files item and returns the
paths it lists.  A block is (:SPLASH LINES), (:TEXT STRING), (:HEADING
TITLE KEY), (:EMPTY STRING), (:SPACE SIZE), with SIZE in rows, or a row:
(:ROW :KIND KIND :ICON ICON :LABEL LABEL :HINT KEY :ACTION ACTION), ACTION
being a function the editor thread calls.  The recent projects' and files'
headings have the dashboard's keys r and f."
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
                 (dolist (path paths) (add (entry-row path :project)))
                 (add '(:empty "No recent projects")))))
          (dashboard:dashboard-recent-files
           (setf group nil)
           (add '(:space 0.75) '(:heading "Recent Files" "f"))
           (let ((paths (funcall entries item)))
             (if paths
                 (dolist (path paths) (add (entry-row path :file)))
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

(defun row-indices (blocks)
  "The indices of BLOCKS' rows."
  (loop :for block :in blocks
        :for i :from 0
        :when (eq :row (first block))
          :collect i))

(defun next-row (blocks selected step)
  "The index of the row STEP rows (1 or -1) from the block SELECTED of
BLOCKS, wrapping around, or the first or last row if SELECTED is NIL; NIL
if there is none."
  (let ((rows (row-indices blocks)))
    (when rows
      (let ((position (and selected (position selected rows))))
        (nth (if position
                 (mod (+ position step) (length rows))
                 (if (plusp step) 0 (1- (length rows))))
             rows)))))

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

(defun row-element (block index colors scale height label-width measure state)
  "A row's ghost button, after Zed's: icon, label and key hint, filled
under the pointer, more while pressed, and while selected.  Its label is
fit to LABEL-WIDTH pixels by MEASURE (see fit-label)."
  (destructuring-bind (&key icon label hint &allow-other-keys) (rest block)
    (let ((id (list :row index))
          (selected (eql index (getf state :selected))))
      (ui:element
       :id id :width :grow :height height :padding (list 0 (* 10 scale))
       :gap (* 10 scale) :radius (* 6 scale) :align-y :center
       :background (cond ((equal id (getf state :pressed)) (theme:color colors :active))
                         ((equal id (getf state :hovered)) (theme:color colors :hover))
                         (selected (theme:color colors :selected)))
       :children (list (ui:element :width (* 22 scale) :align-x :center
                                   :children (list (icon-element icon (theme:color colors (if selected :accent :muted)))))
                       (ui:element :width :grow
                                   :children (list (ui:text-element (fit-label label label-width measure)
                                                                    :color (theme:color colors :text))))
                       (and hint (plusp (length hint)) (key-cap hint colors scale)))))))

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

(defun block-element (block index colors scale height label-width measure state)
  (ecase (first block)
    (:splash
     (ui:element :width :grow :height height :align-x :center
                 :children (list (ui:element
                                  :direction :column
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
    (:row (row-element block index colors scale height label-width measure state))
    (:space (ui:element :height height))))

(defun title-bar (colors scale height)
  "The bar HEIGHT pixels high under the window's transparent title bar, in
the chrome's colour as the editor's title bar is, with the window's title,
which the transparent bar no longer shows, and a hairline under it."
  (ui:element :direction :column :width :grow :height height
              :background (theme:color colors :surface)
              :children (list (ui:element :width :grow :height :grow :align-x :center :align-y :center
                                          :children (list (ui:text-element
                                                           *window-title* :color (theme:color colors :muted))))
                              (theme:hairline colors scale))))

(defun build-welcome (blocks colors scale width height char-height measure state)
  "The welcome window's element tree, WIDTH by HEIGHT pixels at SCALE, for
BLOCKS (see dashboard-blocks) in COLORS (see theme-colors), with rows for
CHAR-HEIGHT and labels measured by MEASURE, and the scroll it was laid out
at, as values.  STATE is a plist: the :HOVERED and :PRESSED element ids, the
:SELECTED block's index, the :SCROLL in pixels, :FOLLOW true to scroll the
selected block into view, and the :TITLE-BAR's height in pixels, if the
window's own title bar is transparent over the content."
  (let* ((heights (mapcar (lambda (block) (block-height block char-height)) blocks))
         (bar (getf state :title-bar))
         (content-height (- height (or bar 0))))
    (multiple-value-bind (top scroll)
        (content-top heights (and (getf state :follow) (getf state :selected))
                     content-height (getf state :scroll 0))
      (let* ((column-width (min (- width (* 32 scale)) (* *column-width* scale)))
             ;; The row's padding, icon, gaps and a key cap's room.
             (label-width (- column-width (* (+ 20 22 10 40) scale)))
             (content (ui:element
                       :width width :height content-height :clip t :align-x :center
                       :padding (list top 0 0 0)
                       :background (theme:color colors :editor)
                       :children (list (ui:element
                                        :direction :column :width column-width
                                        :children (loop :for block :in blocks
                                                        :for block-height :in heights
                                                        :for i :from 0
                                                        :collect (block-element block i colors scale block-height
                                                                                label-width measure state)))))))
        (values
         (if bar
             (ui:element :direction :column :width width :height height
                         :children (list (title-bar colors scale bar) content))
             content)
         scroll)))))

;;; Drawing, on the main thread

(defun welcome-scale (welcome)
  (round (first (display:display-scale (welcome-display welcome)))))

(defun native-title-bar (window)
  "The height in points of WINDOW's own title bar, once it is left
transparent over its content as the editor's is, or NIL, as in full screen
or where it cannot be.  Main thread."
  (let ((nswindow (ffi:cocoa-window window)))
    (and (lem-darwin/titlebar:set-transparent-titlebar nswindow t)
         (lem-darwin/titlebar:titlebar-metrics nswindow))))

(defun title-bar-height (welcome)
  "The height in pixels of WELCOME's window's own title bar (see
native-title-bar), or NIL."
  ;; Again on each drawing: leaving full screen gives the window its own
  ;; title bar back.
  (alexandria:when-let ((height (native-title-bar (welcome-window welcome))))
    (round (* height (welcome-scale welcome)))))

(defun render-welcome (welcome)
  "Draw WELCOME's window."
  (let* ((renderer (welcome-renderer welcome))
         (display (welcome-display welcome))
         (measure (ui-render:display-measure-function display)))
    (multiple-value-bind (width height) (ffi:get-render-output-size renderer)
      (multiple-value-bind (root scroll)
          (build-welcome (welcome-blocks welcome) (theme:theme-colors display) (welcome-scale welcome)
                         width height (display:display-char-height display)
                         (lambda (string) (values (funcall measure string :ui)))
                         (list :hovered (welcome-hovered welcome)
                               :pressed (welcome-pressed welcome)
                               :selected (welcome-selected welcome)
                               :scroll (welcome-scroll welcome)
                               :follow (welcome-follow-selection welcome)
                               :title-bar (title-bar-height welcome)))
        (setf (welcome-scroll welcome) scroll
              (welcome-follow-selection welcome) nil
              (welcome-root welcome) root)
        (ffi:set-render-target renderer nil)
        (ui-render:render-commands (welcome-text-cache welcome) display
                                   (ui:layout root 0 0 width height measure))
        (ffi:render-present renderer)))))

;;; The mouse and the keyboard

(defun row-at (welcome x y)
  "The id of the row under X, Y (in pixels), or NIL."
  (alexandria:when-let* ((root (welcome-root welcome))
                         (element (ui:element-at root x y)))
    (ui:element-id element)))

(defun run-row (welcome index)
  "Run the row at INDEX on the editor thread.  The window closes first,
unless the row is a link, which opens a browser."
  (let ((block (nth index (welcome-blocks welcome))))
    (when (eq :row (first block))
      (unless (eq :link (getf (rest block) :kind))
        (close-welcome))
      (lem:send-event (getf (rest block) :action)))))

(defun select-row (welcome index)
  "Select the block at INDEX, if any, and scroll it into view."
  (when index
    (setf (welcome-selected welcome) index
          (welcome-follow-selection welcome) t)
    (render-welcome welcome)))

(defun key-target (blocks code)
  "What the key of keycode CODE does among BLOCKS, as values: :RUN a row or
:SELECT the first row under a heading, and the block's index; or NIL."
  (let ((key (and (< code 128) (string (code-char code)))))
    (when key
      (alexandria:if-let ((row (position-if (lambda (block)
                                               (and (eq :row (first block))
                                                    (string-equal key (getf (rest block) :hint))))
                                             blocks)))
        (values :run row)
        (alexandria:when-let ((heading (position-if (lambda (block)
                                                       (and (eq :heading (first block))
                                                            (string-equal key (third block))))
                                                     blocks)))
          (alexandria:when-let ((row (position :row blocks :start heading :key #'first)))
            (values :select row)))))))

(defun on-key (welcome code modifiers)
  (let ((shift (logtest modifiers (logior event:+kmod-lshift+ event:+kmod-rshift+)))
        (key (and (< code 128) (code-char code))))
    (flet ((move (step)
             (select-row welcome (next-row (welcome-blocks welcome) (welcome-selected welcome) step))))
      (cond ((= code event:+sdlk-escape+) (close-welcome))
            ((or (= code event:+sdlk-down+) (member key '(#\n #\j))
                 (and (= code event:+sdlk-tab+) (not shift)))
             (move 1))
            ((or (= code event:+sdlk-up+) (member key '(#\p #\k)) (= code event:+sdlk-tab+))
             (move -1))
            ((= code event:+sdlk-return+)
             (alexandria:when-let ((selected (welcome-selected welcome)))
               (run-row welcome selected)))
            (t (multiple-value-bind (what index) (key-target (welcome-blocks welcome) code)
                 (case what
                   (:run (run-row welcome index))
                   (:select (select-row welcome index)))))))))

(defun pixel (welcome value)
  (round (* value (welcome-scale welcome))))

(defun handle-event (event type)
  "Handle EVENT, of TYPE, if it is for the welcome window, and return true
if so.  Main thread."
  (let ((welcome *welcome*))
    (when (and welcome (= (event:event-window-id event) (welcome-id welcome)))
      (flet ((under-mouse ()
               (row-at welcome (pixel welcome (event:mouse-x event)) (pixel welcome (event:mouse-y event))))
             (redraw-if-changed (before)
               (unless (equal before (list (welcome-hovered welcome) (welcome-pressed welcome)))
                 (render-welcome welcome))))
        (let ((before (list (welcome-hovered welcome) (welcome-pressed welcome))))
          (alexandria:switch (type)
            (event:+mouse-motion+
             (setf (welcome-hovered welcome) (under-mouse))
             (redraw-if-changed before))
            (event:+mouse-button-down+
             (setf (welcome-hovered welcome) (under-mouse)
                   (welcome-pressed welcome) (welcome-hovered welcome))
             (redraw-if-changed before))
            (event:+mouse-button-up+
             (let ((id (under-mouse))
                   (pressed (welcome-pressed welcome)))
               (setf (welcome-pressed welcome) nil)
               (if (and pressed (equal pressed id))
                   (progn
                     (setf (welcome-selected welcome) (second id))
                     (run-row welcome (second id))
                     (when *welcome* (render-welcome welcome)))
                   (redraw-if-changed before))))
            (event:+mouse-wheel+
             (setf (welcome-scroll welcome)
                   (max 0 (round (- (welcome-scroll welcome)
                                    (* 3 (display:display-char-height (welcome-display welcome))
                                       (event:wheel-y event))))))
             (render-welcome welcome))
            (event:+key-down+
             (on-key welcome (event:key-code event) (event:key-modifiers event)))
            (event:+window-mouse-leave+
             (setf (welcome-hovered welcome) nil)
             (redraw-if-changed before))
            (event:+window-close-requested+ (close-welcome))
            (event:+window-shown+ (render-welcome welcome))
            (event:+window-exposed+ (render-welcome welcome))
            (event:+window-resized+ (render-welcome welcome))
            (event:+window-pixel-size-changed+ (render-welcome welcome)))))
      t)))

;;; Opening and closing

(defun make-welcome-display (main renderer window scale)
  "A display drawing on RENDERER for WINDOW with MAIN's fonts and colours."
  (let ((display (make-instance 'display:display
                                :font-config (display:display-font-config main)
                                :font (display:display-font main)
                                :renderer renderer
                                :window window
                                :texture nil
                                :char-width (display:display-char-width main)
                                :char-height (display:display-char-height main)
                                :scale (list scale scale))))
    (setf (display:display-foreground-color display) (display:display-foreground-color main)
          (display:display-background-color display)
          (let ((lem-if:*background-color-of-drawing-window* nil))
            (display:display-background-color main)))
    display))

(defun window-height (blocks char-height scale)
  "The height in points the welcome window opens at: room for BLOCKS, in
rows CHAR-HEIGHT pixels high at SCALE, and a margin, within the screen."
  (let ((content (+ (ceiling (reduce #'+ blocks :key (lambda (block) (block-height block char-height)))
                             scale)
                    (* 2 *window-margin*))))
    (max 360 (min content (- (or (ffi:usable-screen-height) 900) 40)))))

(defun show-welcome (blocks)
  "Open the welcome window showing BLOCKS, or bring it to the front with
BLOCKS if it is open.  Main thread."
  (if *welcome*
      (progn
        (setf (welcome-blocks *welcome*) blocks
              (welcome-selected *welcome*) (next-row blocks nil 1)
              (welcome-follow-selection *welcome*) t)
        (render-welcome *welcome*)
        (ffi:raise-window (welcome-window *welcome*)))
      (let* ((main (display:current-display))
             (height (window-height blocks (display:display-char-height main)
                                    (first (display:display-scale main))))
             (window (ffi:create-window *window-title* *window-width* height
                                        :flags '(:resizable :high-pixel-density :hidden)))
             (renderer (ffi:create-renderer window)))
        (ffi:set-window-minimum-size window 360 360)
        ;; The content now reaches under the title bar: make room for the
        ;; bar drawn there.
        (alexandria:when-let ((bar (native-title-bar window)))
          (ffi:set-window-size window *window-width* (+ height (round bar))))
        (multiple-value-bind (pixel-width) (ffi:get-render-output-size renderer)
          (let ((welcome (make-welcome :window window :id (ffi:window-id window)
                                       :renderer renderer
                                       :display (make-welcome-display
                                                 main renderer window
                                                 (max 1 (round pixel-width *window-width*)))
                                       :blocks blocks
                                       :selected (next-row blocks nil 1))))
            (setf *welcome* welcome
                  main:*other-window-event-handler* 'handle-event)
            (render-welcome welcome)
            (ffi:show-window window)
            (ffi:raise-window window))))))

(defun close-welcome ()
  "Close the welcome window, if open, and show the editor's.  Main thread."
  (alexandria:when-let ((welcome *welcome*))
    (setf *welcome* nil)
    (ui-render:release-text-cache (welcome-text-cache welcome))
    (display:close-variable-pitch-font (welcome-display welcome))
    (ffi:destroy-renderer (welcome-renderer welcome))
    (ffi:destroy-window (welcome-window welcome))
    (setf main:*hold-main-window* nil)
    (main:show-main-window)))

(defun open-welcome ()
  "Show the dashboard in the welcome window, for lem-dashboard's
*open-dashboard-function*: return true if it is shown, NIL to leave the
dashboard to its buffer.  At startup, it holds the editor's window back
until it closes."
  (alexandria:when-let ((display (and *welcome-window* (display:current-display))))
    (alexandria:when-let ((blocks (dashboard-blocks dashboard:*dashboard-layout*
                                                    #'dashboard:dashboard-item-shown-entries)))
      (ffi:in-main-thread ()
        (unless (ffi:window-shown-p (display:display-window display))
          (setf main:*hold-main-window* t))
        (handler-case (progn (show-welcome blocks) t)
          (error (condition)
            (setf main:*hold-main-window* nil)
            (main:show-main-window)
            (lem:message "The welcome window could not open: ~A" condition)
            nil))))))

(lem:define-command sdl3-toggle-welcome-window () ()
  "Switch the dashboard between its own window and its buffer."
  (setf *welcome-window* (not *welcome-window*))
  (lem:message "The dashboard opens ~:[in its buffer~;in its own window~]." *welcome-window*))

(setf dashboard:*open-dashboard-function* 'open-welcome)

(lem:add-hook lem:*after-init-hook*
              (lambda ()
                (unless (lem:config :sdl3-welcome-window t)
                  (setf *welcome-window* nil))))
