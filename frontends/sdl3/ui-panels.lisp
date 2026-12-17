(defpackage :lem-sdl3/ui-panels
  (:use :cl)
  (:local-nicknames (:display :lem-sdl3/display)
                    (:dock :lem-sdl3/ui-dock)
                    (:git :lem-sdl3/ui-git)
                    (:theme :lem-sdl3/ui-theme)
                    (:toolbar :lem-sdl3/ui-toolbar)
                    (:ui :lem-sdl3/ui-layout))
  (:export :project-panel
           :outline-panel
           :git-panel
           :project-rows
           :directory-entries)
  (:documentation "Zed's dock panels for the SDL3 window: the project panel,
a tree of the project's files; the outline panel, the current buffer's
definitions; the Git panel, the files changed since HEAD; and buttons for
the terminal and the agent, which Lem shows in buffers of their own."))
(in-package :lem-sdl3/ui-panels)

(defparameter *hidden-names* '(".git" ".DS_Store")
  "Files and directories the project panel leaves out.")

(defparameter *listing-lifetime* 2
  "Seconds a directory's listing is kept before it is read again.")

(defvar *listings* (make-hash-table :test 'equal)
  "Each directory's entries, by namestring, as (TIME ENTRIES): a cache, as
the panel is drawn every frame.")

(defparameter *chevron-right* #xf054 "Font Awesome's chevron right.")
(defparameter *chevron-down* #xf078 "Font Awesome's chevron down.")
(defparameter *folder-icon* #xf07b "Font Awesome's folder.")
(defparameter *folder-open-icon* #xf07c "Font Awesome's open folder.")
(defparameter *file-icon* #xf15b "Font Awesome's file.")

(defparameter *definition-icons*
  '(("functions" . #xf121) ("macros" . #xf0d0) ("classes" . #xf1b2)
    ("variables" . #xf02c) ("packages" . #xf187) ("misc" . #xf111))
  "The Font Awesome icon of each kind of definition in the outline.")

(defclass project-panel (dock:panel)
  ((root :initform nil
         :accessor project-panel-root
         :documentation "The directory the tree shows.")
   (expanded :initform (make-hash-table :test 'equal)
             :reader project-panel-expanded
             :documentation "The directories open in the tree, by
namestring.")
   (revealed :initform nil
             :accessor project-panel-revealed
             :documentation "The file last revealed in the tree: the current
buffer's, whose directories open when it changes."))
  (:default-initargs :name :project :title "Project" :icon #xf0e8 :side :left)
  (:documentation "A tree of the project's files."))

(defclass outline-panel (dock:panel) ()
  (:default-initargs :name :outline :title "Outline" :icon #xf03a :side :left)
  (:documentation "The current buffer's definitions."))

(defclass git-panel (dock:panel) ()
  (:default-initargs :name :git :title "Git" :icon #xf126 :side :left)
  (:documentation "The files changed since HEAD."))

;;; Project panel

(defun directory-entries (directory)
  "DIRECTORY's subdirectories, then its files, each sorted by name, but the
hidden ones (see *hidden-names*), as a list of (PATHNAME DIRECTORY-P)."
  (let* ((key (namestring directory))
         (entry (gethash key *listings*)))
    (if (and entry (<= (- (get-universal-time) (first entry)) *listing-lifetime*))
        (second entry)
        (flet ((name (path)
                 (if (uiop:directory-pathname-p path)
                     (car (last (pathname-directory path)))
                     (file-namestring path))))
          (let ((entries
                  (append
                   (mapcar (lambda (path) (list path t))
                           (sort (remove-if (lambda (path) (member (name path) *hidden-names* :test #'string=))
                                            (ignore-errors (uiop:subdirectories directory)))
                                 #'string< :key #'name))
                   (mapcar (lambda (path) (list path nil))
                           (sort (remove-if (lambda (path) (member (name path) *hidden-names* :test #'string=))
                                            (ignore-errors (uiop:directory-files directory)))
                                 #'string< :key #'name)))))
            (setf (gethash key *listings*) (list (get-universal-time) entries))
            entries)))))

(defun entry-name (path)
  (if (uiop:directory-pathname-p path)
      (car (last (pathname-directory path)))
      (file-namestring path)))

(defun project-rows (root expanded)
  "The rows of the tree of ROOT with the directories in EXPANDED (a table
by namestring) open, as a list of (PATHNAME DIRECTORY-P DEPTH)."
  (labels ((walk (directory depth)
             (loop :for (path directory-p) :in (directory-entries directory)
                   :collect (list path directory-p depth)
                   :when (and directory-p (gethash (namestring path) expanded))
                     :append (walk path (1+ depth)))))
    (walk root 0)))

(defun true-name (path)
  (or (ignore-errors (probe-file path)) path))

(defun reveal-current-file (panel)
  "Open the directories down to the current buffer's file, when it is a new
one under the panel's root, and take the panel to the current project when
the file is outside it.  True if the file is a new one."
  (let* ((buffer (lem:current-buffer))
         (file (and (lem:buffer-filename buffer) (true-name (lem:buffer-filename buffer))))
         (new (and file (not (equal file (project-panel-revealed panel))))))
    (when new
      (setf (project-panel-revealed panel) file)
      (let ((root (project-panel-root panel)))
        (unless (and root (uiop:subpathp file root))
          (setf root (true-name (uiop:ensure-directory-pathname (git:project-root buffer)))
                (project-panel-root panel) root))
        (loop :for directory := (uiop:pathname-directory-pathname file)
                :then (uiop:pathname-parent-directory-pathname directory)
              :while (and (uiop:subpathp directory root) (not (equal directory root)))
              :do (setf (gethash (namestring directory) (project-panel-expanded panel)) t))))
    (unless (project-panel-root panel)
      (setf (project-panel-root panel)
            (true-name (uiop:ensure-directory-pathname (git:project-root buffer)))))
    new))

(defun file-icon (path colors)
  (let ((icon (and (pathname-type path) (lem:icon-string-by-ext (pathname-type path)))))
    (if icon
        (ui:text-element icon :font (list :lem-icon (char-code (char icon 0)))
                              :color (theme:color colors :muted))
        (theme:icon-text *file-icon* (theme:color colors :faint)))))

(defun status-color (status colors)
  (case status
    ((:added :untracked) (theme:color colors :added))
    ((:modified :renamed) (theme:color colors :modified))
    ((:deleted :conflict) (theme:color colors :deleted))))

(defmethod dock:build-panel ((panel project-panel) surface width height scale colors)
  (let* ((revealed (reveal-current-file panel))
         (expanded (project-panel-expanded panel))
         (current (and (lem:buffer-filename (lem:current-buffer))
                       (true-name (lem:buffer-filename (lem:current-buffer)))))
         (rows
           (loop :for (path directory-p depth) :in (project-rows (project-panel-root panel) expanded)
                 :collect
                 (let ((path path) (open (and directory-p (gethash (namestring path) expanded))))
                   (list :id (list :file (namestring path))
                         :depth depth
                         :text (entry-name path)
                         :color (if directory-p
                                    (theme:color colors :text)
                                    (or (status-color (git:file-status path) colors)
                                        (theme:color colors :text)))
                         :selected (equal path current)
                         :children (if directory-p
                                       (list (theme:icon-text (if open *chevron-down* *chevron-right*)
                                                              (theme:color colors :faint))
                                             (theme:icon-text (if open *folder-open-icon* *folder-icon*)
                                                              (theme:color colors :muted)))
                                       (list (ui:element :width (* 12 scale))
                                             (file-icon path colors)))
                         :on-click (if directory-p
                                       (lambda ()
                                         (if (gethash (namestring path) expanded)
                                             (remhash (namestring path) expanded)
                                             (setf (gethash (namestring path) expanded) t))
                                         (lem:redraw-display))
                                       (lambda ()
                                         (lem:find-file (namestring path))
                                         (lem:redraw-display))))))))
    ;; Zed scrolls the tree to the file it reveals.
    (alexandria:when-let ((index (and revealed (position-if (lambda (row) (getf row :selected))
                                                            rows))))
      (dock:scroll-into-view panel index height scale))
    (dock:list-rows surface panel rows width height scale colors)))

;;; Outline panel

(defmethod dock:build-panel ((panel outline-panel) surface width height scale colors)
  (let* ((point (lem:current-point))
         (here (toolbar:current-definition point))
         (rows (loop :for (name line kind) :in (toolbar:buffer-definitions (lem:current-buffer))
                     :collect (let ((line line))
                                (list :id (list :definition name line)
                                      :text name
                                      :selected (equal name here)
                                      :children (list (theme:icon-text
                                                       (or (cdr (assoc kind *definition-icons*
                                                                       :test #'string=))
                                                           #xf111)
                                                       (theme:color colors :accent)))
                                      :on-click (lambda ()
                                                  (lem:run-hooks lem:*set-location-hook*
                                                                 (lem:current-point))
                                                  (lem:move-to-line (lem:current-point) line)
                                                  (lem:redraw-display)))))))
    (if rows
        (dock:list-rows surface panel rows width height scale colors)
        (ui:element :padding (* 12 scale)
                    :children (list (ui:text-element "No definitions in this buffer"
                                                     :color (theme:color colors :faint)))))))

;;; Git panel

(defparameter *status-letters*
  '((:added . "A") (:untracked . "U") (:modified . "M") (:renamed . "R")
    (:deleted . "D") (:conflict . "!"))
  "The letter Zed's Git panel shows for each status.")

(defmethod dock:build-panel ((panel git-panel) surface width height scale colors)
  (let* ((buffer (lem:current-buffer))
         (root (git:git-root (uiop:ensure-directory-pathname (git:project-root buffer))))
         (changes (and root (git:repository-statuses root)))
         (rows (loop :for (path status) :in changes
                     :collect (let ((file (merge-pathnames path root)))
                                (list :id (list :change path)
                                      :text path
                                      :color (status-color status colors)
                                      :children (list (ui:text-element
                                                       (or (cdr (assoc status *status-letters*)) "?")
                                                       :font :mono
                                                       :color (status-color status colors)))
                                      :on-click (unless (eq status :deleted)
                                                  (lambda ()
                                                    (lem:find-file (namestring file))
                                                    (lem:redraw-display))))))))
    (ui:element
     :direction :column :width :grow :height :grow
     :children
     (list (ui:element :padding (list (* 2 scale) (* 12 scale)) :gap (* 6 scale) :clip t
                       :width width
                       :children (list (ui:text-element
                                        (cond ((null root) "Not in a Git repository")
                                              ((null changes) "No changes")
                                              (t (format nil "~D changed file~:P" (length changes))))
                                        :color (theme:color colors :faint))
                                       (when root
                                         (ui:text-element (or (git:current-branch root) "")
                                                          :color (theme:color colors :muted)))))
           (dock:list-rows surface panel rows width (- height (dock:row-height scale)) scale colors)))))

;;; Registration

(dock:register-panel (make-instance 'project-panel))
(dock:register-panel (make-instance 'outline-panel))
(dock:register-panel (make-instance 'git-panel))
(dock:register-panel (make-instance 'dock:panel :name :terminal :title "Terminal" :icon #xf120
                                                :side :bottom :command "terminal"))
(dock:register-panel (make-instance 'dock:panel :name :agent :title "Agent" :icon #xf0eb
                                                :side :right :command "claude-code"))

(lem:add-hook lem:*after-init-hook*
              (lambda ()
                (when (and (lem:config :sdl3-project-panel t) (display:current-display))
                  (dock:open-panel (dock:find-panel :project)))))
