(defpackage :lem-tests/lisp-mode/connection
  (:use :cl :rove)
  (:import-from :lem-lisp-mode)
  (:import-from :lem-fake-interface
                :with-fake-interface)
  (:import-from :lem-lisp-mode/internal
                :open-connection-if-ready
                :slime-connect
                :slime-connect-cancel)
  (:import-from :lem-lisp-mode/connection
                :new-connection
                :*connection-info-timeout*))
(in-package :lem-tests/lisp-mode/connection)

(defclass quiet-timer-manager (lem/common/timer:timer-manager) ()
  (:documentation "Drops the timers' notifications: no retry runs in a test."))

(defmethod lem/common/timer:send-timer-notification ((manager quiet-timer-manager) function)
  (declare (ignore function)))

;;; Servers that accept a connection and are not a Lisp server yet, such as a
;;; port that Docker publishes before the server in the container listens.

(defun call-with-server (handler function)
  "Call FUNCTION with the port of a server that calls HANDLER with the socket of
the one connection it accepts."
  (let* ((listener (usocket:socket-listen "127.0.0.1" 0 :element-type '(unsigned-byte 8)))
         (thread (bt2:make-thread
                  (lambda ()
                    (let ((socket (usocket:socket-accept listener)))
                      (unwind-protect (funcall handler socket)
                        (ignore-errors (usocket:socket-close socket)))))
                  :name "lem-tests connection server")))
    (unwind-protect (funcall function (usocket:get-local-port listener))
      (bt2:join-thread thread)
      (usocket:socket-close listener))))

(defun read-request (socket)
  "Read one request from SOCKET, so that closing it sends EOF and not a reset."
  (lem-lisp-mode/rpc:read-message-from-stream (usocket:socket-stream socket)))

(defun read-until-closed (socket)
  "Read from SOCKET, answering nothing, until the client closes it."
  (loop :while (read-byte (usocket:socket-stream socket) nil nil)))

(defun connection-error (port)
  "The message of the error that connecting to PORT signals, or NIL."
  (handler-case (progn (new-connection "127.0.0.1" port) nil)
    (error (c) (princ-to-string c))))

(deftest server-closes-the-connection
  (call-with-server #'read-request
                    (lambda (port)
                      (ok (search "closed the connection" (connection-error port))))))

;; The server's thread ends only when the client closes its socket, so this
;; also tests that a failed connection does not leave it open.
(deftest server-does-not-answer
  (let ((*connection-info-timeout* 0.1))
    (call-with-server #'read-until-closed
                      (lambda (port)
                        (ok (search "No answer" (connection-error port)))))))

(deftest server-not-up-yet
  (testing "the connection is dropped"
    (call-with-server #'read-request
                      (lambda (port)
                        (ok (null (open-connection-if-ready "127.0.0.1" port))))))
  (testing "nothing listens on the port"
    (ok (null (open-connection-if-ready "127.0.0.1"
                                        (lem/common/socket:random-available-port)))))
  (testing "a server that does not answer is an error, not retried"
    (let ((*connection-info-timeout* 0.1))
      (call-with-server #'read-until-closed
                        (lambda (port)
                          (ok (signals (open-connection-if-ready "127.0.0.1" port))))))))

(deftest slime-connect-waits-until-canceled
  (with-fake-interface ()
    (lem/common/timer:with-timer-manager (make-instance 'quiet-timer-manager)
      (let ((port (lem/common/socket:random-available-port)))
        (slime-connect "127.0.0.1" port)
        (slime-connect-cancel)
        (ok (signals (slime-connect-cancel) 'lem:editor-error)
            "nothing is left to cancel")))))
