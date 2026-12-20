(defpackage :lem-sdl3/ui-titlebar
  (:use :cl)
  (:local-nicknames (:chrome :lem-sdl3/chrome)
                    (:display :lem-sdl3/display)
                    (:ffi :lem-sdl3/ffi)
                    (:git :lem-sdl3/ui-git)
                    (:theme :lem-sdl3/ui-theme)
                    (:tooltip :lem-sdl3/ui-tooltip)
                    (:ui :lem-sdl3/ui-layout)
                    (:ui-surface :lem-sdl3/ui-surface))
  (:export :show-titlebar
           :hide-titlebar
           :titlebar-shown-p
           :sdl3-toggle-titlebar
           :project-name)
  (:documentation "A title bar along the top of the SDL3 window, above the
rest of the chrome, after Zed's: the current project's name and Git branch
at the left, and the user's avatar at the right.  On macOS it takes the
place of the window's own title bar, as Zed's does: that one is made
transparent, leaving the window controls over this bar, which is made as
high as it was, so that they are centred in it, and starts after them.
Dragging it moves the window, and double-clicking it where it has no button
zooms or minimizes the window, as the window's own did."))
(in-package :lem-sdl3/ui-titlebar)

(defvar *titlebar* nil
  "The title bar's surface while it is shown, or NIL.")

(defparameter *titlebar-height* 34
  "The title bar's height in window coordinates (points on macOS).")

(defparameter *code-branch-icon* #xf126
  "Font Awesome's code branch icon.")

(defparameter *controls-gap* 12
  "The room between the window controls and the bar's first item, in
points.")

(defclass titlebar (tooltip:tooltip-surface) ()
  (:default-initargs :side :top :order -30)
  (:documentation "The title bar's surface."))

(defun project-name (buffer)
  "The name of BUFFER's project: its root directory's."
  (let ((root (uiop:ensure-directory-pathname (git:project-root buffer))))
    (or (car (last (pathname-directory root))) "/")))

(defun command-named (name)
  "The command NAME, if it is defined (some come from extensions)."
  (lem:find-command name))

(defun run (name)
  (alexandria:when-let ((command (command-named name)))
    (lem:call-command command nil)
    (lem:redraw-display)))

(defmethod tooltip:element-tooltip ((titlebar titlebar) id)
  (case id
    (:project (values "Switch Project" (tooltip:command-keys
                                        'lem-core/commands/project:project-switch)))
    (:branch (and (command-named "legit-status") "Git Status"))
    (:avatar (values (or (uiop:getenv "USER") "You")))))

(defun avatar (surface colors scale)
  "A circle with the user's initial, as Zed shows the signed-in user."
  (let ((user (or (uiop:getenv "USER") "?")))
    (theme:ghost-button surface :avatar colors
                        (list (ui:element :width (* 20 scale) :height (* 20 scale)
                                          :radius (* 10 scale) :align-x :center :align-y :center
                                          :background (theme:mix (theme:color colors :surface)
                                                                 (theme:color colors :accent) 0.55)
                                          :children (list (ui:text-element
                                                           (string-upcase (subseq user 0 (min 1 (length user))))
                                                           :color (theme:color colors :text)))))
                        :padding (* 2 scale))))

(defun native-window (display)
  (ffi:cocoa-window (display:display-window display)))

(defun native-titlebar (display)
  "The height of DISPLAY's window's own title bar and how far its controls
reach, in points, when this bar is in its place (see set-native-titlebar),
or NIL, as in full screen, where it has none.  Called on the main thread."
  (let ((nswindow (native-window display)))
    ;; Again on each build: leaving full screen gives the window its own
    ;; title bar back.
    (lem-darwin/titlebar:set-transparent-titlebar nswindow t)
    (lem-darwin/titlebar:titlebar-metrics nswindow)))

(defun double-click-on-bar-p (titlebar first second)
  "Return true if neither press of a double-click on TITLEBAR, at FIRST and
SECOND, each (X Y), was where it has a
button: a click on a button then beside it is no double-click on the bar."
  (not (or (ui-surface:element-under titlebar (first first) (second first))
           (ui-surface:element-under titlebar (first second) (second second)))))

(defmethod chrome:surface-double-click ((titlebar titlebar) first second window-origin)
  "When neither press was where TITLEBAR has a button, do what a
double-click on the window's own title bar would, as the user set it in
System Settings: macOS does not, as the bar is the window's content.
Queued, not waited for, so that this thread is free to redraw each step of
a zoom's animation; not done if by then the window is no longer at
WINDOW-ORIGIN, where it was at the second press."
  (when (double-click-on-bar-p titlebar first second)
    (alexandria:when-let ((display (display:current-display)))
      (lem-darwin/titlebar:dispatch-titlebar-double-click (native-window display)
                                                          window-origin))))

(defmethod chrome:surface-drag-window ((titlebar titlebar) x y)
  "Drag the window, as its own title bar would, for a press on TITLEBAR at
X, Y that was not on a button.  macOS does not drag it from the bar (see
set-native-titlebar), so that a press that drags the window is known for
sure to be no click."
  (and (not (ui-surface:element-under titlebar x y))
       (alexandria:when-let ((display (display:current-display)))
         (let ((nswindow (native-window display)))
           ;; Not in full screen, where the window has no title bar of its
           ;; own and is not to be moved.
           (and (lem-darwin/titlebar:titlebar-metrics nswindow)
                (lem-darwin/titlebar:drag-window nswindow))))))

(defun set-native-titlebar (transparent)
  "Leave the window's own title bar transparent, its controls over this
bar, when TRANSPARENT, and drag the window from this bar instead of letting
macOS while the window is key (see chrome:surface-drag-window); otherwise
give it back."
  (alexandria:when-let ((display (display:current-display)))
    (ffi:in-main-thread ()
      (let ((window (native-window display)))
        (lem-darwin/titlebar:set-transparent-titlebar window transparent)
        (lem-darwin/titlebar:refuse-window-drag window transparent)))))

(defun fit-native-titlebar (titlebar height)
  "Make TITLEBAR as high as the window's own title bar, HEIGHT points (or
NIL for none), whose place it takes, so that the window controls are
centred in it."
  (let ((size (if height (round height) *titlebar-height*)))
    (unless (= size (chrome:surface-size titlebar))
      (lem:send-event (lambda () (chrome:resize-surface titlebar size))))))

(defun build-titlebar (surface width height scale)
  "The title bar's elements: project and branch at the left, after the
window controls, the avatar at the right, over a one-point rule."
  (declare (ignore width height))
  (multiple-value-bind (native-height controls) (native-titlebar (display:current-display))
    (fit-native-titlebar surface native-height)
    (titlebar-elements surface scale (if controls (round (+ controls *controls-gap*)) 0))))

(defun titlebar-elements (surface scale controls)
  "The title bar's elements, its first item CONTROLS points from the left
edge (past the window controls)."
  (let* ((colors (theme:theme-colors (display:current-display)))
         (buffer (lem:current-buffer))
         (root (git:project-root buffer))
         (branch (git:current-branch (or (git:git-root root) root)))
         (button-padding (list (* 3 scale) (* 8 scale))))
    (ui:element :direction :column :width :grow :height :grow
                :background (theme:color colors :surface)
                :children
                (list (ui:element
                       :width :grow :height :grow :align-y :center
                       :padding (list 0 (* 8 scale) 0 (* (max 8 controls) scale))
                       :gap (* 2 scale)
                       :children
                       (list (theme:ghost-button
                              surface :project colors
                              (list (ui:text-element (project-name buffer)
                                                     :color (theme:color colors :text)))
                              :padding button-padding
                              :on-click (lambda () (run "project-switch")))
                             (when branch
                               (theme:ghost-button
                                surface :branch colors
                                (list (theme:icon-text *code-branch-icon* (theme:color colors :faint))
                                      (ui:text-element branch :color (theme:color colors :muted)))
                                :padding button-padding
                                :on-click (lambda () (run "legit-status"))))
                             (ui:element :width :grow)
                             (avatar surface colors scale)))
                      (theme:hairline colors scale)))))

(defun titlebar-shown-p ()
  "True if the title bar is shown."
  (not (null *titlebar*)))

(defun show-titlebar ()
  "Show the title bar along the top of the window."
  (unless *titlebar*
    (setf *titlebar* (make-instance 'titlebar :size *titlebar-height* :build #'build-titlebar))
    (chrome:register-surface *titlebar*)
    (set-native-titlebar t)))

(defun hide-titlebar ()
  "Hide the title bar, giving its room back to the editor."
  (alexandria:when-let ((titlebar *titlebar*))
    (tooltip:forget-surface titlebar)
    (setf *titlebar* nil)
    (chrome:unregister-surface titlebar)
    (set-native-titlebar nil)))

(lem:define-command sdl3-toggle-titlebar () ()
  "Show or hide the SDL3 frontend's title bar."
  (if (titlebar-shown-p)
      (hide-titlebar)
      (show-titlebar)))

(lem:add-hook lem:*after-init-hook*
              (lambda ()
                (when (and (lem:config :sdl3-titlebar t) (display:current-display))
                  (show-titlebar))))
