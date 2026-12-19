(defpackage :lem-sdl3/tests/ui-dock
  (:use :cl :rove)
  (:local-nicknames (:dock :lem-sdl3/ui-dock)
                    (:panels :lem-sdl3/ui-panels)))
(in-package :lem-sdl3/tests/ui-dock)

(defun call-with-tree (function)
  "Call FUNCTION with a scratch directory holding b/, a/ (with a/inner.txt),
z.txt, c.lisp and a .git/ the panel hides."
  (let ((root (uiop:ensure-directory-pathname
               (format nil "~A/tree-~36R/" (uiop:temporary-directory) (random (expt 36 8))))))
    (dolist (path '("a/" "b/" ".git/"))
      (ensure-directories-exist (merge-pathnames path root)))
    (dolist (path '("z.txt" "c.lisp" "a/inner.txt"))
      (alexandria:write-string-into-file "x" (merge-pathnames path root)))
    (unwind-protect (funcall function (probe-file root))
      (uiop:delete-directory-tree root :validate t))))

(defun names (rows)
  (mapcar (lambda (row)
            (destructuring-bind (path directory-p depth) row
              (format nil "~A~A~:[~;/~]" (make-string (* 2 depth) :initial-element #\Space)
                      (if directory-p (car (last (pathname-directory path))) (file-namestring path))
                      directory-p)))
          rows))

(deftest the-project-tree-lists-directories-first
  (call-with-tree
   (lambda (root)
     (let ((expanded (make-hash-table :test 'equal)))
       (ok (equal (names (panels:project-rows root expanded)) '("a/" "b/" "c.lisp" "z.txt"))
           "directories, then files, by name, .git hidden")
       (setf (gethash (namestring (merge-pathnames "a/" root)) expanded) t)
       (ok (equal (names (panels:project-rows root expanded))
                  '("a/" "  inner.txt" "b/" "c.lisp" "z.txt"))
           "an open directory's entries under it")))))

(deftest panels-toggle-their-dock
  (let ((lem-sdl3/chrome::*surfaces* '())
        (lem-sdl3/ui-dock::*docks* '())
        (panel (make-instance 'dock:panel :name :test :title "Test" :icon 0 :side :left)))
    (dock:toggle-panel panel)
    (ok (dock:panel-open-p panel))
    (ok (eq :left (lem-sdl3/chrome:surface-side (first lem-sdl3/chrome::*surfaces*))))
    (dock:toggle-panel panel)
    (ok (not (dock:panel-open-p panel)) "and closes it")))

(deftest revealing-a-row-scrolls-to-it
  (ok (= 0 (lem-sdl3/ui-dock::scroll-showing 3 0 10)) "a row in view keeps the scroll")
  (ok (= 25 (lem-sdl3/ui-dock::scroll-showing 30 0 10)) "one below is brought to the middle")
  (ok (= 15 (lem-sdl3/ui-dock::scroll-showing 20 40 10)) "and one above")
  (ok (= 0 (lem-sdl3/ui-dock::scroll-showing 2 40 10)) "never before the first row"))
