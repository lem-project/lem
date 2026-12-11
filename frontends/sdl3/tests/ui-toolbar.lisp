(defpackage :lem-sdl3/tests/ui-toolbar
  (:use :cl :rove)
  (:local-nicknames (:toolbar :lem-sdl3/ui-toolbar)))
(in-package :lem-sdl3/tests/ui-toolbar)

(deftest colours-mix-between-the-theme-s
  (let ((color (lem-sdl3/ui-theme:mix (lem:make-color 0 0 0) (lem:make-color 200 100 50) 0.5)))
    (ok (equal (list (lem:color-red color) (lem:color-green color) (lem:color-blue color))
               '(100 50 25)))))

(deftest the-toolbar-comes-and-goes
  (let ((lem-sdl3/chrome::*surfaces* '())
        (toolbar::*toolbar* nil))
    (toolbar:show-toolbar)
    (ok (toolbar:toolbar-shown-p))
    (ok (= 1 (length lem-sdl3/chrome::*surfaces*)) "as one chrome surface")
    (toolbar:show-toolbar)
    (ok (= 1 (length lem-sdl3/chrome::*surfaces*)) "once")
    (toolbar:hide-toolbar)
    (ok (not (toolbar:toolbar-shown-p)))
    (ok (null lem-sdl3/chrome::*surfaces*))))

(deftest the-toolbar-s-commands-exist
  (dolist (item toolbar:*toolbar-items*)
    (unless (eq item :separator)
      (ok (fboundp (third item)) (format nil "~A runs a command" (second item))))))


(deftest breadcrumbs-are-the-path-from-the-project-s-root
  (let* ((root (uiop:ensure-directory-pathname
                (format nil "~A/crumbs-~36R/" (uiop:temporary-directory) (random (expt 36 8)))))
         (buffer (lem:make-buffer "crumbs.lisp" :temporary t)))
    (ensure-directories-exist (merge-pathnames ".git/" root))
    (ensure-directories-exist (merge-pathnames "src/" root))
    (unwind-protect
         (progn
           (setf (lem:buffer-filename buffer) (namestring (merge-pathnames "src/crumbs.lisp" root)))
           (ok (equal (toolbar:breadcrumb-path buffer) '("src" "crumbs.lisp"))))
      (uiop:delete-directory-tree root :validate t))
    (ok (equal (toolbar:breadcrumb-path (lem:make-buffer "*notes*" :temporary t)) '("*notes*"))
        "a buffer with no file is its name")))
