(defpackage :lem-dashboard/tests
  (:use :cl :rove)
  (:local-nicknames (:dashboard :lem-dashboard))
  (:import-from :lem-fake-interface
                :with-fake-interface))
(in-package :lem-dashboard/tests)

(defclass fixed-files (dashboard:dashboard-recent-files) ()
  (:documentation "Recent files that are always the same two."))

(defmethod dashboard:dashboard-item-shown-entries ((item fixed-files))
  '("/tmp/a.lisp" "/tmp/b.lisp"))

(defun test-layout ()
  (list (make-instance 'dashboard:dashboard-splash :splash-texts '("Hello"))
        (make-instance 'fixed-files)
        (make-instance 'dashboard:dashboard-command
                       :display-text "Tutorial (t)" :action-command (lambda ()))
        (make-instance 'dashboard:dashboard-command
                       :display-text "Scratch (l)" :action-command (lambda ()))
        (make-instance 'dashboard:dashboard-url
                       :display-text "GitHub (g)" :url "https://example.com")))

(defun call-with-dashboard (function)
  (lem:with-current-buffers ()
    (with-fake-interface ()
      (let ((dashboard:*dashboard-layout* (test-layout)))
        (unwind-protect
             (progn
               (dashboard:open-dashboard)
               (funcall function (lem:current-point)))
          (alexandria:when-let ((buffer (lem:get-buffer dashboard:*dashboard-buffer-name*)))
            (lem:delete-buffer buffer)))))))

(defun row (point)
  "What the keyboard is on at POINT, as a path or the item's display text."
  (let ((row (dashboard:dashboard-selected-row point)))
    (cond ((null row) nil)
          ((cdr row) (cdr row))
          (t (dashboard:display-text (car row))))))

(deftest opening-the-dashboard-lands-on-an-item
  (call-with-dashboard
   (lambda (point)
     (ok (equal "/tmp/a.lisp" (row point)) "the first one"))))

(deftest next-and-previous-go-from-item-to-item
  (call-with-dashboard
   (lambda (point)
     (let ((visited (loop :repeat 5
                          :do (dashboard:dashboard-next-item)
                          :collect (row point))))
       (ok (equal '("/tmp/b.lisp" "Tutorial (t)" "Scratch (l)" "GitHub (g)" "/tmp/a.lisp")
                  visited)
           "every item in turn, then around"))
     (dashboard:dashboard-previous-item)
     (ok (equal "GitHub (g)" (row point)) "and back around"))))

(deftest a-row-without-an-item-selects-nothing
  (call-with-dashboard
   (lambda (point)
     (lem:buffer-start point)
     (ok (null (dashboard:dashboard-selected-row point)) "the splash"))))

(deftest a-frontend-may-show-the-dashboard-its-own-way
  (lem:with-current-buffers ()
    (with-fake-interface ()
      (let* ((shown 0)
             (dashboard:*dashboard-layout* (test-layout))
             (dashboard:*open-dashboard-function* (lambda () (incf shown) t)))
        (dashboard:open-dashboard)
        (ok (= 1 shown))
        (ok (null (lem:get-buffer dashboard:*dashboard-buffer-name*)) "no buffer"))
      (let ((dashboard:*dashboard-layout* (test-layout))
            (dashboard:*open-dashboard-function* (constantly nil)))
        (unwind-protect
             (progn
               (dashboard:open-dashboard)
               (ok (equal dashboard:*dashboard-buffer-name*
                          (lem:buffer-name (lem:current-buffer)))
                   "unless it declines"))
          (lem:delete-buffer (lem:get-buffer dashboard:*dashboard-buffer-name*)))))))
