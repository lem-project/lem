(defpackage :lem-sdl3/tests/ui-gutter
  (:use :cl :rove)
  (:local-nicknames (:gutter :lem-sdl3/ui-gutter)
                    (:git :lem-sdl3/ui-git)))
(in-package :lem-sdl3/tests/ui-gutter)

(deftest hunks-mark-the-rows-showing-them
  ;; Rows show lines 10 to 15, line 12 wrapped over two rows.
  (let ((lines '(10 11 12 12 13 14 15)))
    (ok (equal (gutter:hunk-marks '((:added 11 2)) lines) '((:added 1 3)))
        "a bar beside every row of the lines, wrapped ones too")
    (ok (equal (gutter:hunk-marks '((:deleted 13 0)) lines) '((:deleted 5 0)))
        "a wedge at the top of the line after the removed ones")
    (ok (null (gutter:hunk-marks '((:modified 1 3) (:deleted 40 0)) lines))
        "nothing for lines out of view")))

(defun git (root &rest args)
  (uiop:run-program (list* "git" "-C" (namestring root) "-c" "user.email=t@t" "-c" "user.name=t"
                           args)))

(deftest a-buffer-s-hunks-follow-its-edits
  (let ((root (uiop:ensure-directory-pathname
               (format nil "~A/gutter-~36R/" (uiop:temporary-directory) (random (expt 36 8))))))
    (ensure-directories-exist root)
    (unwind-protect
         (let ((file (merge-pathnames "a.txt" root)))
           (alexandria:write-string-into-file (format nil "one~%two~%three~%") file)
           (git root "init" "-q")
           (git root "add" ".")
           (git root "commit" "-qm" "init")
           (let ((buffer (lem:find-file-buffer file)))
             (unwind-protect
                  (progn
                    (lem:insert-string (lem:buffer-end-point buffer) (format nil "four~%"))
                    (git:buffer-hunks buffer)
                    (ok (loop :repeat 100
                              :thereis (equal (git:buffer-hunks buffer) '((:added 4 1)))
                              :do (sleep 0.05))
                        "the unsaved line is added"))
               (lem:delete-buffer buffer))))
      (uiop:delete-directory-tree root :validate t))))
