(defpackage :lem-sdl3/tests/ui-tabbar
  (:use :cl :rove)
  (:local-nicknames (:tabbar :lem-sdl3/ui-tabbar)))
(in-package :lem-sdl3/tests/ui-tabbar)

(defun file-buffer (name)
  (let ((buffer (lem:make-buffer name :temporary t)))
    (setf (lem:buffer-filename buffer) (format nil "/tmp/~A" name))
    buffer))

(deftest tabs-keep-the-order-files-were-opened-in
  (let* ((lem-sdl3/ui-tabbar::*tab-order* '())
         (a (file-buffer "a.lisp"))
         (b (file-buffer "b.lisp"))
         (scratch (lem:make-buffer "*scratch-ish*" :temporary t)))
    (setf lem-sdl3/ui-tabbar::*tab-order* (list b a))
    (ok (equal (subseq (tabbar:tab-buffers b) 0 2) (list b a))
        "the order they got tabs in")
    (ok (eq scratch (car (last (tabbar:tab-buffers scratch))))
        "a buffer with no file has a tab only while it is current")
    (ok (not (member scratch (tabbar:tab-buffers a))))
    (lem:delete-buffer b)
    (ok (equal (subseq (tabbar:tab-buffers a) 0 1) (list a)) "a killed buffer loses its tab")))
