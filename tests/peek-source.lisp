(defpackage :lem-tests/peek-source
  (:use :cl :rove :lem)
  (:import-from :lem-fake-interface
                :with-fake-interface)
  (:import-from :lem/common/timer
                :timer-manager
                :with-timer-manager
                :with-idle-timers
                :update-idle-timers))
(in-package :lem-tests/peek-source)

(defclass testing-timer-manager (timer-manager) ())

(defvar *current-time* 0
  "The time of the testing-timer-manager, in microseconds.")

(defmethod lem/common/timer::get-microsecond-time ((timer-manager testing-timer-manager))
  *current-time*)

(defun make-source-buffer ()
  "Return a buffer of 60 lines, \"line 1\" to \"line 60\"."
  (let ((buffer (make-buffer "*peek-source test*" :enable-undo-p nil)))
    (loop :for i :from 1 :to 60
          :do (insert-string (buffer-point buffer) (format nil "line ~D~%" i)))
    (buffer-start (buffer-point buffer))
    buffer))

(defun peek-lines (buffer line-numbers)
  "Open the peek windows on LINE-NUMBERS of BUFFER."
  (lem/peek-source:with-collecting-sources (collector)
    (dolist (line-number line-numbers)
      (let ((line-number line-number))
        (lem/peek-source:with-appending-source
            (point :move-function (lambda ()
                                    (let ((point (copy-point (buffer-point buffer) :temporary)))
                                      (move-to-line point line-number)
                                      point)))
          (insert-string point (format nil "line ~D" line-number)))))))

(defun call-with-peek-windows (function)
  "Call FUNCTION with the window the peek windows were opened from."
  (with-current-buffers ()
    (with-fake-interface ()
      (with-timer-manager (make-instance 'testing-timer-manager)
        (let ((*current-time* 0)
              (lem/common/timer::*idle-timer-list* '())
              (lem/common/timer::*processed-idle-timer-list* '())
              (buffer (make-source-buffer)))
          (switch-to-buffer buffer)
          (let ((window (current-window)))
            (peek-lines buffer '(5 45))
            (unwind-protect (funcall function window)
              (lem/peek-source::finalize-peek-source))))))))

(defun be-idle ()
  "Run the idle timers that are due after a second without a command."
  (with-idle-timers ()
    (incf *current-time* 1000000)
    (update-idle-timers)))

(deftest the-source-follows-the-selected-line
  (call-with-peek-windows
   (lambda (window)
     (declare (ignore window))
     (call-command 'lem/peek-source:peek-source-next nil)
     (be-idle)
     (ok (= 45 (line-number-at-point
                (lem:window-point lem/peek-source::*source-window*)))))))

(deftest closing-the-peek-windows-before-the-source-is-shown
  (call-with-peek-windows
   (lambda (window)
     (call-command 'lem/peek-source:peek-source-next nil)
     (lem/peek-source::peek-source-quit)
     (ok (eq window (current-window)))
     (ok (progn (be-idle) t) "no timer uses the deleted windows")
     (ok (eq window (current-window))))))
