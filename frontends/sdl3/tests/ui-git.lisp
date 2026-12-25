(defpackage :lem-sdl3/tests/ui-git
  (:use :cl :rove)
  (:local-nicknames (:git :lem-sdl3/ui-git)))
(in-package :lem-sdl3/tests/ui-git)

(defun call-with-repository (function &key worktree)
  "Call FUNCTION with the root of a scratch repository whose HEAD is on
branch topic: a .git directory, or with WORKTREE a .git file pointing at
one, as in a git worktree."
  (let* ((root (uiop:ensure-directory-pathname
                (format nil "~A/ui-git-~36R/" (uiop:temporary-directory) (random (expt 36 8)))))
         (git-dir (if worktree (merge-pathnames "bare/worktrees/w/" root) (merge-pathnames ".git/" root))))
    (ensure-directories-exist git-dir)
    (alexandria:write-string-into-file (format nil "ref: refs/heads/topic~%")
                                       (merge-pathnames "HEAD" git-dir))
    (when worktree
      (alexandria:write-string-into-file (format nil "gitdir: ~A~%" (namestring git-dir))
                                         (merge-pathnames ".git" root)))
    (ensure-directories-exist (merge-pathnames "src/" root))
    (unwind-protect (funcall function (probe-file root))
      (uiop:delete-directory-tree root :validate t))))

(deftest the-branch-comes-from-head
  (call-with-repository
   (lambda (root)
     (ok (equal root (git:git-root (merge-pathnames "src/" root))) "found from inside")
     (ok (equal "topic" (git:current-branch root))))))

(deftest a-worktree-s-branch-comes-from-its-gitdir
  (call-with-repository
   (lambda (root)
     (ok (equal "topic" (git:current-branch root))))
   :worktree t))

(deftest porcelain-statuses
  (let ((table (git:parse-porcelain (format nil " M a.lisp~%?? b.lisp~%A  c.lisp~%R  d -> e.lisp~%UU f.lisp~% D g.lisp~%"))))
    (ok (eq :modified (gethash "a.lisp" table)))
    (ok (eq :untracked (gethash "b.lisp" table)))
    (ok (eq :added (gethash "c.lisp" table)))
    (ok (eq :renamed (gethash "e.lisp" table)) "a rename under its new name")
    (ok (eq :conflict (gethash "f.lisp" table)))
    (ok (eq :deleted (gethash "g.lisp" table)))))
