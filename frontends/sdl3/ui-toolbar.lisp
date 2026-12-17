(defpackage :lem-sdl3/ui-toolbar
  (:use :cl)
  (:local-nicknames (:display :lem-sdl3/display)
                    (:git :lem-sdl3/ui-git)
                    (:theme :lem-sdl3/ui-theme)
                    (:tooltip :lem-sdl3/ui-tooltip)
                    (:ui :lem-sdl3/ui-layout))
  (:export :*toolbar-items*
           :*show-toolbar*
           :breadcrumb-row
           :toolbar-tooltip
           :breadcrumb-path
           :current-definition
           :buffer-definitions
           :sdl3-toggle-toolbar)
  (:documentation "Each pane's toolbar, after Zed's toolbar over the
editor: breadcrumbs at the left, the path of the pane's file in its project
and the definition its cursor is in, and quick-action icon buttons at the
right, with no frame until the pointer is over them and a tooltip with the
command's name and key after a moment's hover.  Its colours follow the
editor's theme.  The row is drawn in each pane's header, under its tabs
(see lem-sdl3/ui-panes)."))
(in-package :lem-sdl3/ui-toolbar)

(defvar *toolbar-items*
  '((#xf002 "Search in Buffer" lem/isearch:isearch-forward)
    (#xf00e "Search in Project" lem/grep:project-grep)
    :separator
    (#xf0db "Split Right" lem:split-active-window-horizontally)
    (#xf0c9 "Split Down" lem:split-active-window-vertically))
  "The toolbar's quick actions, left to right at its right end: each (ICON
LABEL COMMAND), ICON being a Font Awesome code point and LABEL its tooltip,
or :SEPARATOR for a divider.  Set it in your init file; the toolbar reads it
every frame.")

(defparameter *chevron* "›"
  "What separates the breadcrumbs.")

(defvar *show-toolbar* t
  "True to show each pane's toolbar in its header.")

(defparameter *button-size* 24
  "The side of a toolbar button's square, in window coordinates.")

(defun run-command (window command)
  "Run COMMAND in WINDOW, which becomes current, as the toolbar's button
does."
  (unless (lem:deleted-window-p window)
    (setf (lem:current-window) window)
    (lem:call-command command nil)
    (lem:redraw-display)))

(defun button-id (window item)
  (list :toolbar window (second item)))

(defun toolbar-tooltip (id)
  "The tooltip of a toolbar row's element ID, as values, or NIL."
  (when (consp id)
    (case (first id)
      (:path (values "Find File in Project"
                     (tooltip:command-keys 'lem-core/commands/project:project-find-file)))
      (:definition (values "Go to Definition in File"
                           (tooltip:command-keys 'lem/detective:detective-all)))
      (:toolbar (alexandria:when-let ((item (find (third id) (remove :separator *toolbar-items*)
                                                  :key #'second :test #'equal)))
                  (values (second item) (tooltip:command-keys (third item))))))))

(defun toolbar-button (surface window item scale colors)
  "A ghost icon button running ITEM's command in WINDOW."
  (theme:icon-button surface (button-id window item) colors (first item) *button-size* scale
                     :on-click (lambda () (run-command window (third item)))))

(defun breadcrumb-path (buffer)
  "The parts of BUFFER's file's path from its project's root, or its name if
it visits no file."
  (let ((file (lem:buffer-filename buffer)))
    (if file
        (let* ((root (git:project-root buffer))
               (relative (if root
                             ;; True names on both sides, as one may be a link.
                             (enough-namestring (merge-pathnames
                                                 (file-namestring file)
                                                 (or (probe-file (directory-namestring file))
                                                     (directory-namestring file)))
                                                (or (probe-file root)
                                                    (uiop:ensure-directory-pathname root)))
                             file)))
          (remove "" (uiop:split-string (namestring relative) :separator "/") :test #'string=))
        (list (lem:buffer-name buffer)))))

(defun refresh-definitions (buffer)
  "Have Lem's detective find BUFFER's definitions again if BUFFER changed
since it last did, when BUFFER is current and its mode tells the detective
how."
  (let ((search (lem:variable-value 'lem/language-mode:detective-search :buffer buffer))
        (tick (lem:buffer-modified-tick buffer)))
    (when (and search
               (eq buffer (lem:current-buffer))
               (not (eql tick (lem:buffer-value buffer 'definitions-tick))))
      (lem/detective:search-references search)
      (setf (lem:buffer-value buffer 'definitions-tick) tick))))

(defun current-definition (point)
  "The name of the definition POINT is in or after, as Lem's detective
finds the definitions of its buffer, or NIL."
  (ignore-errors
   (refresh-definitions (lem:point-buffer point))
   (let ((best nil))
     (alexandria:when-let ((references (lem/detective:buffer-references (lem:point-buffer point))))
       (maphash (lambda (kind references)
                  (declare (ignore kind))
                  (dolist (reference references)
                    ;; By line: a definition's point is at its name, after
                    ;; the start of its line.
                    (let ((line (lem:line-number-at-point
                                 (lem/detective:reference-point reference))))
                      (when (and (<= line (lem:line-number-at-point point))
                                 (or (null best)
                                     (< (lem:line-number-at-point
                                         (lem/detective:reference-point best))
                                        line)))
                        (setf best reference)))))
                references))
     (and best (lem/detective:reference-name best)))))

(defun buffer-definitions (buffer)
  "BUFFER's definitions as Lem's detective finds them, when BUFFER is
current, as a list of (NAME LINE KIND) in line order, KIND being one of
the detective's: \"functions\", \"classes\", \"packages\", \"variables\",
\"macros\" or \"misc\"."
  (ignore-errors
   (refresh-definitions buffer)
   (let ((definitions '()))
     (alexandria:when-let ((references (lem/detective:buffer-references buffer)))
       (maphash (lambda (kind references)
                  (dolist (reference references)
                    (push (list (lem/detective:reference-name reference)
                                (lem:line-number-at-point (lem/detective:reference-point reference))
                                kind)
                          definitions)))
                references))
     (sort definitions #'< :key #'second))))

(defun breadcrumbs (surface window colors scale)
  "The path of WINDOW's file and its definition, each a ghost button: the
path finds a file in the project, the definition goes to another."
  (let* ((buffer (lem:window-buffer window))
         (path (breadcrumb-path buffer))
         (definition (current-definition (lem:window-point window))))
    (flet ((crumbs (parts)
             (loop :for (part . more) :on parts
                   :collect (ui:text-element part :color (theme:color colors (if more :muted :text)))
                   :when more
                     :collect (ui:text-element *chevron* :color (theme:color colors :faint)))))
      (list (theme:ghost-button surface (list :path window) colors (crumbs path)
                                :padding (list (* 2 scale) (* 6 scale)) :radius (* 4 scale)
                                :on-click (lambda ()
                                            (run-command window
                                                         'lem-core/commands/project:project-find-file)))
            (when definition
              (ui:text-element *chevron* :color (theme:color colors :faint)))
            (when definition
              (theme:ghost-button surface (list :definition window) colors
                                  (list (ui:text-element definition :color (theme:color colors :text)))
                                  :padding (list (* 2 scale) (* 6 scale)) :radius (* 4 scale)
                                  :on-click (lambda () (run-command window 'lem/detective:detective-all))))))))

(defun breadcrumb-row (surface window colors scale height)
  "WINDOW's toolbar, HEIGHT pixels high, in the colours of the editor's
theme: the breadcrumbs and the quick actions over a one-point rule along
its bottom."
  (ui:element :direction :column :width :grow :height height
              :background (theme:color colors :editor)
              :children
              (list (ui:element :width :grow :height :grow :align-y :center :clip t
                                :padding (list 0 (* 6 scale)) :gap (* 2 scale)
                                :children (append
                                           (breadcrumbs surface window colors scale)
                                           (list (ui:element :width :grow))
                                           (loop :for item :in *toolbar-items*
                                                 :collect (if (eq item :separator)
                                                              (theme:divider colors scale)
                                                              (toolbar-button surface window item scale
                                                                              colors)))))
                    (theme:hairline colors scale))))

(lem:define-command sdl3-toggle-toolbar () ()
  "Show or hide the toolbar in the SDL3 frontend's pane headers."
  (setf *show-toolbar* (not *show-toolbar*))
  (lem:redraw-display))

(lem:add-hook lem:*after-init-hook*
              (lambda ()
                (setf *show-toolbar* (and (lem:config :sdl3-toolbar t) t))))
