(defpackage :lem-sdl3/ui-titlebar
  (:use :cl)
  (:local-nicknames (:chrome :lem-sdl3/chrome)
                    (:display :lem-sdl3/display)
                    (:git :lem-sdl3/ui-git)
                    (:theme :lem-sdl3/ui-theme)
                    (:tooltip :lem-sdl3/ui-tooltip)
                    (:ui :lem-sdl3/ui-layout))
  (:export :show-titlebar
           :hide-titlebar
           :titlebar-shown-p
           :sdl3-toggle-titlebar
           :project-name)
  (:documentation "A title bar along the top of the SDL3 window, above the
rest of the chrome, after Zed's: the current project's name and Git branch
at the left, and the user's avatar at the right.  The window's own title
bar keeps the window controls."))
(in-package :lem-sdl3/ui-titlebar)

(defvar *titlebar* nil
  "The title bar's surface while it is shown, or NIL.")

(defparameter *titlebar-height* 34
  "The title bar's height in window coordinates (points on macOS).")

(defparameter *code-branch-icon* #xf126
  "Font Awesome's code branch icon.")

(defclass titlebar (tooltip:tooltip-surface) ()
  (:default-initargs :side :top :order -30)
  (:documentation "The title bar's surface."))

(defun project-root (buffer)
  "The root of BUFFER's project, or its directory if it is in none."
  (let ((directory (lem:buffer-directory buffer)))
    (or (ignore-errors (lem-core/commands/project:find-root directory))
        directory)))

(defun project-name (buffer)
  "The name of BUFFER's project: its root directory's."
  (let ((root (uiop:ensure-directory-pathname (project-root buffer))))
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

(defun build-titlebar (surface width height scale)
  "The title bar's elements: project and branch at the left, the avatar at
the right, over a one-point rule."
  (declare (ignore width height))
  (let* ((colors (theme:theme-colors (display:current-display)))
         (buffer (lem:current-buffer))
         (root (project-root buffer))
         (branch (git:current-branch (or (git:git-root root) root)))
         (button-padding (list (* 3 scale) (* 8 scale))))
    (ui:element :direction :column :width :grow :height :grow
                :background (theme:color colors :surface)
                :children
                (list (ui:element
                       :width :grow :height :grow :align-y :center
                       :padding (list 0 (* 8 scale)) :gap (* 2 scale)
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
    (chrome:register-surface *titlebar*)))

(defun hide-titlebar ()
  "Hide the title bar, giving its room back to the editor."
  (alexandria:when-let ((titlebar *titlebar*))
    (tooltip:forget-surface titlebar)
    (setf *titlebar* nil)
    (chrome:unregister-surface titlebar)))

(lem:define-command sdl3-toggle-titlebar () ()
  "Show or hide the SDL3 frontend's title bar."
  (if (titlebar-shown-p)
      (hide-titlebar)
      (show-titlebar)))

(lem:add-hook lem:*after-init-hook*
              (lambda ()
                (when (and (lem:config :sdl3-titlebar) (display:current-display))
                  (show-titlebar))))
