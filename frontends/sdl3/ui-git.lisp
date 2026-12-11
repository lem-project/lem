(defpackage :lem-sdl3/ui-git
  (:use :cl)
  (:export :project-root
           :git-root
           :current-branch
           :file-status
           :repository-statuses
           :refresh-statuses
           :parse-porcelain
           :buffer-hunks
           :parse-hunks)
  (:documentation "What the chrome shows of the project and Git, read
without blocking the editor: the project a buffer is in, the repository a file is in, its branch (read from HEAD), and each
file's status (from git status, run on a thread of its own and kept until
it runs again)."))
(in-package :lem-sdl3/ui-git)

(defparameter *status-lifetime* 3
  "Seconds a repository's file statuses are kept before git status runs
again.")

(defvar *statuses* (make-hash-table :test 'equal)
  "Each repository's file statuses, by its root's namestring, as (TIME
TABLE): TABLE maps a file's path from the root to its status.  Written by
the thread that runs git status; read by the chrome.")

(defvar *buffer-hunks* (make-hash-table :test 'eq :weakness :key)
  "Each buffer's changes from HEAD as it is now, unsaved edits included, as
(TICK HUNKS RUNNING): see buffer-hunks.")

(defvar *statuses-lock* (bt2:make-lock :name "ui-git statuses"))

(defvar *roots* (make-hash-table :test 'equal)
  "The repository root of each directory asked about, by its namestring, or
:NONE: a cache, since the chrome asks every frame.")

(defun project-root (buffer)
  "The root of BUFFER's project, or its directory if it is in none."
  (let ((directory (lem:buffer-directory buffer)))
    (or (ignore-errors (lem-core/commands/project:find-root directory))
        directory)))

(defun find-git-root (directory)
  (loop :for dir := (uiop:ensure-directory-pathname directory)
          :then (uiop:pathname-parent-directory-pathname dir)
        :repeat 64
        :when (probe-file (merge-pathnames ".git" dir))
          :return (probe-file dir)
        :until (equal dir (uiop:pathname-parent-directory-pathname dir))))

(defun git-root (directory)
  "The root of the Git repository DIRECTORY is in, as a true name, or NIL."
  (let* ((key (namestring directory))
         (root (bt2:with-lock-held (*statuses-lock*) (gethash key *roots*))))
    (unless root
      (setf root (or (ignore-errors (find-git-root directory)) :none))
      (bt2:with-lock-held (*statuses-lock*) (setf (gethash key *roots*) root)))
    (if (eq root :none) nil root)))

(defun git-directory (root)
  "The .git directory of the repository at ROOT, following the gitdir: line
of a worktree's .git file."
  (let ((dot-git (merge-pathnames ".git" root)))
    (if (uiop:directory-exists-p dot-git)
        (uiop:ensure-directory-pathname dot-git)
        (let ((line (ignore-errors (uiop:read-file-line dot-git))))
          (when (and line (alexandria:starts-with-subseq "gitdir: " line))
            (uiop:ensure-directory-pathname
             (merge-pathnames (string-trim " " (subseq line 8)) root)))))))

(defun current-branch (root)
  "The branch checked out in the repository at ROOT, or the first seven
characters of the commit when none is, or NIL."
  (alexandria:when-let* ((dir (git-directory root))
                         (head (ignore-errors (uiop:read-file-line (merge-pathnames "HEAD" dir)))))
    (if (alexandria:starts-with-subseq "ref: refs/heads/" head)
        (subseq head 16)
        (subseq head 0 (min 7 (length head))))))

(defun parse-porcelain (output)
  "A table of the statuses in OUTPUT, git status --porcelain's, by path:
:ADDED, :MODIFIED, :DELETED, :RENAMED, :UNTRACKED or :CONFLICT."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (line (uiop:split-string output :separator '(#\Newline)))
      (when (> (length line) 3)
        (let* ((code (subseq line 0 2))
               (path (subseq line 3))
               (arrow (search " -> " path)))
          (setf (gethash (if arrow (subseq path (+ arrow 4)) path) table)
                (cond ((string= code "??") :untracked)
                      ((or (find #\U code) (string= code "AA") (string= code "DD")) :conflict)
                      ((find #\R code) :renamed)
                      ((find #\A code) :added)
                      ((find #\D code) :deleted)
                      (t :modified))))))
    table))

(defun run-git-status (root)
  "Run git status in ROOT and keep what it says."
  (let ((output (ignore-errors
                 (uiop:run-program (list "git" "-C" (namestring root) "status"
                                         "--porcelain=v1" "--untracked-files=normal")
                                   :output :string :ignore-error-status t))))
    (bt2:with-lock-held (*statuses-lock*)
      (setf (gethash (namestring root) *statuses*)
            (list (get-universal-time) (parse-porcelain (or output "")))))
    (lem:send-event #'lem:redraw-display)))

(defun refresh-statuses (root)
  "Run git status in ROOT again, on a thread of its own."
  (bt2:with-lock-held (*statuses-lock*)
    ;; Marks the statuses as fresh, so a frame drawn meanwhile does not start
    ;; another run.
    (let ((entry (gethash (namestring root) *statuses*)))
      (setf (gethash (namestring root) *statuses*)
            (list (get-universal-time) (if entry (second entry) (make-hash-table :test 'equal))))))
  (bt2:make-thread (lambda () (run-git-status root)) :name "ui-git status"))

(defun repository-statuses (root)
  "The changed files of the repository at ROOT, as a list of (PATH STATUS)
sorted by path, PATH from ROOT (see parse-porcelain).  They are git
status's last, refreshed as file-status's are."
  (let ((entry (bt2:with-lock-held (*statuses-lock*)
                 (gethash (namestring root) *statuses*))))
    (when (or (null entry) (> (- (get-universal-time) (first entry)) *status-lifetime*))
      (refresh-statuses root))
    (when entry
      (sort (loop :for path :being :the :hash-keys :of (second entry)
                    :using (:hash-value status)
                  :collect (list path status))
            #'string< :key #'first))))

(defun file-status (file)
  "FILE's Git status (see parse-porcelain), or NIL if it is unchanged or
not in a repository.  The statuses are git status's last; if they are old,
git status runs again, and the chrome redraws when it is done."
  (alexandria:when-let ((root (git-root (uiop:pathname-directory-pathname file))))
    (let ((entry (bt2:with-lock-held (*statuses-lock*)
                   (gethash (namestring root) *statuses*))))
      (when (or (null entry) (> (- (get-universal-time) (first entry)) *status-lifetime*))
        (refresh-statuses root))
      (alexandria:when-let ((truename (and entry (probe-file file))))
        (gethash (enough-namestring truename root) (second entry))))))

(defun parse-hunks (output)
  "The hunks of OUTPUT, git diff -U0's, as a list of (KIND START COUNT) in
the new file's lines: KIND is :ADDED or :MODIFIED for COUNT lines from
START, or :DELETED for lines removed after line START (COUNT 0)."
  (loop :for line :in (uiop:split-string output :separator '(#\Newline))
        :when (alexandria:starts-with-subseq "@@ -" line)
          :collect (destructuring-bind (old new)
                       (subseq (uiop:split-string line :separator " ") 1 3)
                     (flet ((range (text)
                              (let* ((text (subseq text 1))
                                     (comma (position #\, text)))
                                (list (parse-integer text :end comma)
                                      (if comma (parse-integer text :start (1+ comma)) 1)))))
                       (destructuring-bind (old-start old-count) (range old)
                         (declare (ignore old-start))
                         (destructuring-bind (new-start new-count) (range new)
                           (cond ((zerop old-count) (list :added new-start new-count))
                                 ((zerop new-count) (list :deleted new-start 0))
                                 (t (list :modified new-start new-count)))))))))

(defun head-text (root relative)
  "The text of RELATIVE, a path from ROOT, at HEAD, or NIL if it is not in
HEAD."
  (multiple-value-bind (output error-output status)
      (ignore-errors
       (uiop:run-program (list "git" "-C" (namestring root) "show"
                               (format nil "HEAD:~A" relative))
                         :output :string :error-output nil :ignore-error-status t))
    (declare (ignore error-output))
    (and output (eql status 0) output)))

(defun diff-texts (old new)
  "The hunks (see parse-hunks) turning the text OLD into NEW."
  (uiop:with-temporary-file (:pathname old-file :stream old-stream :direction :output
                             :prefix "lem-git-old")
    (write-string old old-stream)
    (finish-output old-stream)
    (uiop:with-temporary-file (:pathname new-file :stream new-stream :direction :output
                               :prefix "lem-git-new")
      (write-string new new-stream)
      (finish-output new-stream)
      (parse-hunks (or (ignore-errors
                        (uiop:run-program (list "git" "diff" "--no-index" "--no-color"
                                                "--no-ext-diff" "-U0" "--"
                                                (namestring old-file) (namestring new-file))
                                          :output :string :ignore-error-status t))
                       "")))))

(defun run-buffer-diff (buffer root relative text tick)
  (let ((hunks (alexandria:when-let ((old (head-text root relative)))
                 (diff-texts old text))))
    (bt2:with-lock-held (*statuses-lock*)
      (setf (gethash buffer *buffer-hunks*) (list tick hunks nil)))
    (lem:send-event #'lem:redraw-display)))

(defun buffer-hunks (buffer)
  "BUFFER's changes from HEAD as it is now, unsaved edits included (see
parse-hunks), or NIL if its file is not in HEAD.  They are git diff's last;
when BUFFER has changed since, git diff runs again on a thread of its own,
one at a time, and the chrome redraws when it is done.  Call it where
BUFFER's text may be read: on the editor thread, or while it waits."
  (alexandria:when-let* ((file (lem:buffer-filename buffer))
                         (directory (probe-file (uiop:pathname-directory-pathname file)))
                         (root (git-root directory)))
    (let ((tick (lem:buffer-modified-tick buffer))
          (entry (bt2:with-lock-held (*statuses-lock*) (gethash buffer *buffer-hunks*))))
      (unless (or (eql tick (first entry)) (third entry))
        (let ((text (lem:buffer-text buffer))
              (relative (enough-namestring (merge-pathnames (file-namestring file) directory)
                                           root)))
          (bt2:with-lock-held (*statuses-lock*)
            (setf (gethash buffer *buffer-hunks*) (list (first entry) (second entry) t)))
          (bt2:make-thread (lambda () (run-buffer-diff buffer root relative text tick))
                           :name "ui-git buffer diff")))
      (second entry))))
