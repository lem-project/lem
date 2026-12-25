(defpackage :lem-tests/lisp-mode/connection
  (:use :cl :rove)
  (:import-from :lem-lisp-mode)
  (:import-from :lem-fake-interface
                :with-fake-interface)
  (:import-from :lem-lisp-mode/internal
                :make-connection-if-ready
                :*localhost*
                :finish-pending-connection
                :slime-connect
                :slime-connect-cancel
                :switch-connection
                :current-connection
                :remove-and-change-connection
                :lisp-eval-internal)
  (:import-from :lem-lisp-mode/connection
                :new-connection
                :*connection-info-timeout*
                :abort-all
                :close-connection
                :connection-port
                :connection
                :connection-continuations))
(in-package :lem-tests/lisp-mode/connection)

(defclass quiet-timer-manager (lem/common/timer:timer-manager) ()
  (:documentation "Drops the timers' notifications: the spinner does not run in a test."))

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

(deftest an-interrupted-wait-goes-on
  (let ((*connection-info-timeout* 0.5)
        (client (bt2:current-thread))
        (start (get-internal-real-time)))
    (call-with-server (lambda (socket)
                        (read-request socket)
                        (bt2:interrupt-thread client (lambda ()))
                        (read-until-closed socket))
                      (lambda (port)
                        (ok (search "No answer" (connection-error port)))
                        (ok (<= 0.5 (/ (- (get-internal-real-time) start)
                                       internal-time-units-per-second)))))))

(deftest server-not-up-yet
  (testing "the connection is dropped"
    (call-with-server #'read-request
                      (lambda (port)
                        (ok (null (make-connection-if-ready "127.0.0.1" port))))))
  (testing "nothing listens on the port"
    (ok (null (make-connection-if-ready "127.0.0.1"
                                        (lem/common/socket:random-available-port)))))
  (testing "a server that does not answer is an error, not retried"
    (let ((*connection-info-timeout* 0.1))
      (call-with-server #'read-until-closed
                        (lambda (port)
                          (ok (signals (make-connection-if-ready "127.0.0.1" port)))))))
  (testing "nor is \"localhost\" tried after it"
    (let ((*connection-info-timeout* 0.1))
      (call-with-server #'read-until-closed
                        (lambda (port)
                          (ok (search "at 127.0.0.1:"
                                      (handler-case (make-connection-if-ready *localhost* port)
                                        (error (c) (princ-to-string c))))))))))

;; The server's thread ends only when the client closes its socket.
(deftest connection-made-after-the-cancel-is-closed
  (call-with-server #'read-until-closed
                    (lambda (port)
                      (finish-pending-connection
                       :canceled
                       (make-instance 'connection
                                      :hostname "127.0.0.1"
                                      :port port
                                      :socket (usocket:socket-connect
                                               "127.0.0.1" port
                                               :element-type '(unsigned-byte 8))))
                      (pass "closed"))))

(deftest abort-all-calls-every-continuation
  (let ((connection (make-instance 'connection))
        (calls 0))
    (flet ((fail (value)
             (declare (ignore value))
             (incf calls)
             (error "aborted")))
      (setf (connection-continuations connection)
            (list (cons 1 #'fail) (cons 2 #'fail))))
    (ok (signals (abort-all connection "test")))
    (ok (= calls 2))
    (ok (null (connection-continuations connection)))))

(deftest slime-connect-waits-until-canceled
  (with-fake-interface ()
    (lem/common/timer:with-timer-manager (make-instance 'quiet-timer-manager)
      (let ((port (lem/common/socket:random-available-port)))
        (slime-connect "127.0.0.1" port)
        (slime-connect-cancel)
        (ok (signals (slime-connect-cancel) 'lem:editor-error)
            "nothing is left to cancel")))))

(deftest choosing-another-connection-stops-the-wait
  (with-fake-interface ()
    (lem/common/timer:with-timer-manager (make-instance 'quiet-timer-manager)
      (let ((old-connection (current-connection)))
        (unwind-protect
             (progn
               (slime-connect "127.0.0.1" (lem/common/socket:random-available-port))
               (switch-connection (make-instance 'connection))
               (ok (signals (slime-connect-cancel) 'lem:editor-error)
                   "nothing is left to cancel"))
          (setf (current-connection) old-connection))))))

;; An event loop inside the evaluation, as that of a prompt it opened, takes
;; the event that ends the evaluation.
(deftest evaluation-aborted-during-its-prompt-ends
  (with-fake-interface ()
    (flet ((evaluate ()
             (lisp-eval-internal
              (lambda (connection arg &key continuation &allow-other-keys)
                (declare (ignore connection arg))
                (lem:send-event
                 (lambda ()
                   (funcall continuation '(:abort "test"))
                   (handler-case (lem:receive-event 1)
                     (lem:editor-error ()))
                   (return-from evaluate :still-waiting))))
              nil
              "CL-USER")))
      (ok (signals (evaluate) 'lem:editor-error)))))

(deftest evaluation-that-was-not-sent-is-aborted-later
  (with-fake-interface ()
    (let ((abort nil))
      (ok (signals (lisp-eval-internal
                    (lambda (connection arg &key continuation &allow-other-keys)
                      (declare (ignore connection arg))
                      (setf abort continuation)
                      (error "broken pipe"))
                    nil
                    "CL-USER")))
      (funcall abort '(:abort "test"))
      (ok (null (lem:receive-event 0.1)) "the event does nothing"))))

(deftest slime-connect-connects-once-the-server-is-up
  (with-fake-interface ()
    (lem/common/timer:with-timer-manager (make-instance 'quiet-timer-manager)
      (let ((old-connection (current-connection))
            (port (lem/common/socket:random-available-port)))
        (flet ((connected-p ()
                 (and (current-connection)
                      (not (eq (current-connection) old-connection)))))
          (slime-connect "127.0.0.1" port nil)
          (ok (not (connected-p)))
          (micros:create-server :port port :dont-close t)
          (unwind-protect
               (progn
                 (loop :repeat 100
                       :until (connected-p)
                       :do (lem:receive-event 0.1))
                 (ok (connected-p))
                 (ok (eql port (connection-port (current-connection))))
                 (ok (signals (slime-connect-cancel) 'lem:editor-error)
                     "the wait is over"))
            (when (connected-p)
              (let ((connection (current-connection)))
                (remove-and-change-connection connection)
                (close-connection connection)))
            (setf (current-connection) old-connection)
            (micros:stop-server port)))))))
