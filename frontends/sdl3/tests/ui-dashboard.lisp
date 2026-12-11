(defpackage :lem-sdl3/tests/ui-dashboard
  (:use :cl :rove)
  (:local-nicknames (:dashboard :lem-dashboard)
                    (:chrome :lem-sdl3/chrome)
                    (:ui-dashboard :lem-sdl3/ui-dashboard)))
(in-package :lem-sdl3/tests/ui-dashboard)

(defclass own-item (dashboard:dashboard-item) ()
  (:documentation "An item of a user's own, which the chrome does not know."))

(defun layout ()
  (list (make-instance 'dashboard:dashboard-splash :splash-texts (list (format nil "~%Lem~%")))
        (make-instance 'dashboard:dashboard-recent-files)
        (make-instance 'dashboard:dashboard-command :display-text "Tutorial (t)"
                                                    :action-command 'ignore)
        (make-instance 'dashboard:dashboard-command :display-text "Scratch (l)"
                                                    :action-command 'ignore)
        (make-instance 'dashboard:dashboard-url :display-text "GitHub (g)" :url "https://example.com")))

(defun blocks (layout)
  (ui-dashboard:dashboard-blocks layout (constantly '("/tmp/a.lisp"))))

(deftest blocks-follow-the-layout
  (let* ((layout (layout))
         (blocks (blocks layout))
         (kinds (mapcar #'first blocks)))
    (ok (equal '("Lem") (second (first blocks))) "the splash, without its blank lines")
    (ok (equal '(:splash :space :space :heading :row :space :heading :row :row :space :heading :row)
               kinds))
    (ok (equal '("Recent Files" "Get Started" "Links")
               (mapcar #'second (remove :heading blocks :key #'first :test-not #'eq)))
        "the commands share one heading")
    (let ((rows (remove :row blocks :key #'first :test-not #'eq)))
      (ok (equal '(nil "t" "l" "g") (mapcar (lambda (row) (getf (rest row) :hint)) rows))
          "key hints from the (x) suffixes")
      (ok (equal (cons (second layout) "/tmp/a.lisp") (getf (rest (first rows)) :key))
          "a file's row is keyed as dashboard-selected-row gives it")
      (ok (equal (list (third layout)) (getf (rest (second rows)) :key))
          "and a command's"))))

(deftest an-item-of-the-user-s-own-keeps-the-text-dashboard
  (ok (null (blocks (append (layout) (list (make-instance 'own-item)))))))

(deftest content-is-centered-or-scrolled-to-the-selection
  (ok (equal '(20 0) (multiple-value-list (ui-dashboard:content-top '(10 10 10) nil 90 0)))
      "content that fits sits a third of the way down")
  (ok (equal '(0 0) (multiple-value-list (ui-dashboard:content-top '(50 50 50) 0 100 0)))
      "the top of taller content")
  (ok (equal '(-50 50) (multiple-value-list (ui-dashboard:content-top '(50 50 50) 2 100 0)))
      "scrolled to show the selected block")
  (ok (equal '(-30 30) (multiple-value-list (ui-dashboard:content-top '(50 50 50) nil 100 30)))
      "or as the wheel left it")
  (ok (equal '(-50 50) (multiple-value-list (ui-dashboard:content-top '(50 50 50) nil 100 999)))
      "but no further than its end"))

(deftest the-mouse-passes-outside-the-dashboard
  (let ((ui-dashboard::*window-states* (list (list :window 0 nil '(100 100 200 200))))
        (surface (make-instance 'ui-dashboard::dashboard-surface)))
    (ok (chrome:surface-hit-p surface 150 150))
    (ng (chrome:surface-hit-p surface 50 150))
    (ng (chrome:surface-hit-p surface 150 300))))

(deftest a-symbol-before-a-label-is-no-part-of-it
  (let ((row (find :row (blocks (list (make-instance 'dashboard:dashboard-command
                                                     :display-text "⚒ Tutorial (t)"
                                                     :action-command 'ignore)))
                   :key #'first)))
    (ok (equal "Tutorial" (getf (rest row) :label)))
    (ok (integerp (getf (rest row) :icon)) "the chrome's own icon instead")))

(deftest a-long-label-keeps-its-end
  (let ((measure #'length))
    (ok (equal "short" (ui-dashboard::fit-label "short" 10 measure)))
    (ok (equal "…/b/c.lisp" (ui-dashboard::fit-label "~/a/b/c.lisp" 10 measure)))
    (ok (equal "…" (ui-dashboard::fit-label "abc" 0 measure)))))
