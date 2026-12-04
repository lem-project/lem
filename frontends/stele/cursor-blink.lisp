(defpackage :lem-stele/cursor-blink
  (:use :cl)
  (:export :*cursor-blink*
           :*cursor-blink-interval*
           :*cursor-blinks*
           :make-cursor-blink
           :cursor-blink-off-p
           :blink-step
           :restart-cursor-blink))
(in-package :lem-stele/cursor-blink)

;;; The cursor blinks while the editor waits for input, as in the SDL
;;; frontends: Lem draws the current window without its cursor while
;;; lem-if:cursor-blink-off-p is true, and redraws after an idle timer
;;; runs, so a timer that changes the phase is all the blink needs.

(defvar *cursor-blink* t
  "When true, the cursor blinks while the editor waits for input.")

(defvar *cursor-blink-interval* 500
  "The milliseconds that the cursor stays shown, then hidden, in a blink.")

(defvar *cursor-blinks* 10
  "How many times the cursor blinks after the last input before it stays
shown, so that an idle editor stops drawing; NIL to blink without end.")

(defclass cursor-blink ()
  ((off-p :initform nil :accessor cursor-blink-off-p
          :documentation "True while the blink hides the cursor.")
   (count :initform 0 :accessor cursor-blink-count
          :documentation "The blinks since the last input.")
   (timer :initform nil :accessor cursor-blink-timer
          :documentation "The idle timer of the next change of phase, or NIL."))
  (:documentation "The state of a blinking cursor.  Its phase changes on a
one-shot idle timer that each change starts again: input ends the editor's
idle time, so the cursor stays shown for a whole interval after it."))

(defun make-cursor-blink ()
  "Return the state of a cursor that is shown and does not blink yet."
  (make-instance 'cursor-blink))

(defun blink-step (blink)
  "Change BLINK's phase: hide a shown cursor, or show a hidden one, which
ends a blink.  True while BLINK goes on blinking: not after *cursor-blinks*
blinks."
  (cond ((cursor-blink-off-p blink)
         (setf (cursor-blink-off-p blink) nil)
         (incf (cursor-blink-count blink))
         (or (null *cursor-blinks*)
             (< (cursor-blink-count blink) *cursor-blinks*)))
        (t
         (setf (cursor-blink-off-p blink) t)
         t)))

(defun start-blink-timer (blink)
  (setf (cursor-blink-timer blink)
        (lem:start-timer (lem:make-idle-timer
                          (lambda ()
                            (setf (cursor-blink-timer blink) nil)
                            (if (and *cursor-blink* (blink-step blink))
                                (start-blink-timer blink)
                                (setf (cursor-blink-off-p blink) nil)))
                          :name "lem-stele cursor blink")
                         *cursor-blink-interval*)))

(defun restart-cursor-blink (blink)
  "Show BLINK's cursor and, when *cursor-blink* is true, blink it from the
start once the editor has been idle for *cursor-blink-interval*.  True when
the cursor was hidden: the display needs drawing.  The editor thread, which
owns the timers."
  (let ((timer (shiftf (cursor-blink-timer blink) nil)))
    (when timer
      (lem:stop-timer timer)))
  (prog1 (cursor-blink-off-p blink)
    (setf (cursor-blink-off-p blink) nil
          (cursor-blink-count blink) 0)
    (when *cursor-blink*
      (start-blink-timer blink))))
