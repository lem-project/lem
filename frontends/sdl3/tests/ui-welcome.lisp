(defpackage :lem-sdl3/tests/ui-welcome
  (:use :cl :rove)
  (:local-nicknames (:dashboard :lem-dashboard)
                    (:ui :lem-sdl3/ui-layout)
                    (:welcome :lem-sdl3/ui-welcome)))
(in-package :lem-sdl3/tests/ui-welcome)

(defclass own-item (dashboard:dashboard-item) ()
  (:documentation "An item of a user's own, which the window cannot show."))

(defun layout ()
  (list (make-instance 'dashboard:dashboard-recent-projects)
        (make-instance 'dashboard:dashboard-recent-files)
        (make-instance 'dashboard:dashboard-command :display-text "⚒ Tutorial (t)"
                                                    :action-command 'ignore)
        (make-instance 'dashboard:dashboard-command :display-text "Scratch (l)"
                                                    :action-command 'ignore)
        (make-instance 'dashboard:dashboard-url :display-text "GitHub (g)" :url "https://example.com")
        (make-instance 'dashboard:dashboard-footer-message :messages '("Happy Coding!"))))

(defun entries (item)
  (if (typep item 'dashboard:dashboard-recent-projects)
      '("/tmp/project/")
      '()))

(defun blocks () (welcome:dashboard-blocks (layout) #'entries))

(defun rows (blocks)
  (remove :row blocks :key #'first :test-not #'eq))

(defun headings (blocks)
  (mapcar #'second (remove :heading blocks :key #'first :test-not #'eq)))

(deftest the-blocks-follow-the-layout
  (let ((blocks (blocks)))
    (ok (equal '("Recent Projects" "Recent Files" "Get Started" "Links") (headings blocks))
        "the commands share one heading, the links another")
    (ok (equal '("/tmp/project/" "Tutorial" "Scratch" "GitHub")
               (mapcar (lambda (row) (getf (rest row) :label)) (rows blocks)))
        "a command's label drops the symbol before its words")
    (ok (equal '(nil "t" "l" "g") (mapcar (lambda (row) (getf (rest row) :hint)) (rows blocks)))
        "with its key")
    (ok (find '(:empty "No recent files") blocks :test #'equal) "an empty list says so")
    (ok (find '(:text "Happy Coding!") blocks :test #'equal) "the footer")))

(deftest an-item-of-the-user-s-own-keeps-the-text-dashboard
  (ok (null (welcome:dashboard-blocks (append (layout) (list (make-instance 'own-item))) #'entries))))

(deftest the-keys-move-from-row-to-row
  (let* ((blocks (blocks))
         (rows (loop :for block :in blocks :for i :from 0 :when (eq :row (first block)) :collect i)))
    (ok (= (first rows) (welcome:next-row blocks nil 1)) "the first row first")
    (ok (= (second rows) (welcome:next-row blocks (first rows) 1)))
    (ok (= (first rows) (welcome:next-row blocks (car (last rows)) 1)) "wrapping at the end")
    (ok (= (car (last rows)) (welcome:next-row blocks (first rows) -1)) "and at the start")
    (ok (null (welcome:next-row '((:text "x")) nil 1)) "nothing to select")))

(deftest the-content-is-centered-or-scrolled
  (ok (= 100 (welcome:content-top '(50 50) nil 400 0)) "a third of the room left above it")
  (multiple-value-bind (top scroll) (welcome:content-top '(100 100 100 100 100) 4 300 0)
    (ok (and (= -200 top) (= 200 scroll)) "scrolled to show the selection"))
  (multiple-value-bind (top scroll) (welcome:content-top '(100 100 100 100 100) nil 300 999)
    (ok (and (= -200 top) (= 200 scroll)) "no further than the end")))

(deftest the-window-has-a-row-for-each-row
  (let* ((blocks (blocks))
         (colors (list :editor (lem:make-color 0 0 0) :text (lem:make-color 255 255 255)
                       :muted (lem:make-color 150 150 150) :faint (lem:make-color 100 100 100)
                       :border (lem:make-color 50 50 50) :accent (lem:make-color 0 0 255)
                       :hover (lem:make-color 30 30 30) :active (lem:make-color 40 40 40)
                       :selected (lem:make-color 20 20 20)))
         (root (welcome:build-welcome blocks colors 1 640 760 16 #'length
                                      (list :selected (welcome:next-row blocks nil 1))))
         (ids (remove nil (mapcar #'ui:element-id (ui:elements-in-draw-order root)))))
    (ok (equal (loop :for block :in blocks :for i :from 0
                     :when (eq :row (first block)) :collect (list :row i))
               ids))))

(deftest a-long-label-keeps-its-end
  (ok (equal "short" (welcome:fit-label "short" 10 #'length)))
  (ok (equal "…/b/c.lisp" (welcome:fit-label "~/a/b/c.lisp" 10 #'length))))

(deftest a-transparent-title-bar-gets-the-chrome-s-bar
  (let* ((surface (lem:make-color 9 9 9))
         (editor (lem:make-color 0 0 0))
         (colors (list :editor editor :surface surface
                       :text (lem:make-color 255 255 255) :muted (lem:make-color 150 150 150)
                       :faint (lem:make-color 100 100 100) :border (lem:make-color 50 50 50)
                       :accent (lem:make-color 0 0 255) :hover (lem:make-color 30 30 30)
                       :active (lem:make-color 40 40 40) :selected (lem:make-color 20 20 20)))
         (blocks (blocks)))
    (flet ((tree (bar)
             (let ((root (welcome:build-welcome blocks colors 1 640 760 16 #'length
                                                (list :title-bar bar))))
               (ui:layout root 0 0 640 760 (lambda (string font) (declare (ignore font))
                                             (values (length string) 16)))
               root)))
      (let ((root (tree 28)))
        (ok (eq surface (ui:element-background (first (ui:element-children root))))
            "a bar in the chrome's colour on top")
        (ok (= 732 (ui:element-height (second (ui:element-children root)))) "the content below it"))
      (ok (eq editor (ui:element-background (tree nil)))
          "no bar where the window keeps its own title bar"))))
