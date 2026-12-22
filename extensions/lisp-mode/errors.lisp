(defpackage :lem-lisp-mode/errors
  (:use :cl)
  (:export :disconnected
           :change-connection))
(in-package :lem-lisp-mode/errors)

;; An error, so that the handlers of ERROR around a connection attempt see it:
;; signaled with ERROR, any other condition they miss enters the debugger, which
;; freezes the editor.
(define-condition disconnected (error)
  ()
  (:documentation "The Lisp server closed the connection.")
  (:report "The Lisp server closed the connection (it may still be starting up)"))

(define-condition change-connection (simple-condition)
  ())
