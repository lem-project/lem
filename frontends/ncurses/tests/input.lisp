(defpackage :lem-ncurses/tests/input
  (:use :cl :rove))
(in-package :lem-ncurses/tests/input)

;; Exercise the real get-event dispatch without opening a curses display.
;; These input functions are internal to the backend; restoring their
;; definitions keeps the headless test process independent of a real tty.
(defun call-with-input (text function)
  "Call FUNCTION with a string or list of input codes, without native curses."
  (let* ((queue (etypecase text
                  (string (map 'list #'char-code text))
                  (list (copy-list text))))
         (symbols '(lem-ncurses/input::getch charms/ll:wtimeout charms/ll:ungetch))
         (functions (mapcar #'symbol-function symbols))
         (reads 0))
    (unwind-protect
         (progn
           (setf (symbol-function 'lem-ncurses/input::getch)
                 (lambda ()
                   (assert (< (incf reads) (+ 20 (length text))) ()
                           "get-event did not finish reading the test input")
                   (if queue (pop queue) -1))
                 (symbol-function 'charms/ll:wtimeout)
                 (lambda (&rest arguments) (declare (ignore arguments)))
                 (symbol-function 'charms/ll:ungetch)
                 (lambda (code) (push code queue)))
           (funcall function))
      (loop :for symbol :in symbols
            :for function :in functions
            :do (setf (symbol-function symbol) function)))))

(defun call-without-mouse-package (function)
  "Hide any optional mouse package for FUNCTION, restoring its name afterwards."
  (let* ((package (find-package :lem-mouse-sgr1006))
         (name (and package (package-name package)))
         (nicknames (and package (package-nicknames package))))
    (unwind-protect
         (progn
           (when package
             (rename-package package (symbol-name (gensym "HIDDEN-MOUSE-"))
                             (remove "LEM-MOUSE-SGR1006" nicknames :test #'string=)))
           (funcall function))
      (when package (rename-package package name nicknames)))))

(defun next-event ()
  "Read the next event from the backend under test."
  (lem-ncurses/input:get-event))

(deftest mouse-reports-without-the-optional-parser-are-ignored
  (call-without-mouse-package
   (lambda ()
     (dolist (report '("0;12;4M" "0;12;4m" "64;12;4M" "65;12;4M"))
       (call-with-input
        (format nil "~C[<~Ax" #\Escape report)
        (lambda ()
          (ok (lem:match-key (next-event) :sym "x")
              "the entire report is ignored and the following key is preserved")))))))

(deftest incomplete-mouse-reports-preserve-the-next-key
  (call-without-mouse-package
   (lambda ()
     (call-with-input
      (format nil "~C[<0;12;x" #\Escape)
      (lambda () (ok (lem:match-key (next-event) :sym "x")))))))

(deftest incomplete-mouse-reports-stop-at-the-input-timeout
  (call-without-mouse-package
   (lambda ()
     (call-with-input
      (append (map 'list #'char-code (format nil "~C[<0;12;" #\Escape))
              (list -1 (char-code #\x)))
      (lambda ()
        (ok (lem:match-key (next-event) :sym "x")))))))

(deftest an-available-mouse-parser-still-receives-the-report
  (let* ((existing (find-package :lem-mouse-sgr1006))
         (package (or existing (make-package :lem-mouse-sgr1006 :use nil)))
         (symbol (intern "PARSE-MOUSE-EVENT" package))
         (old-function (and (fboundp symbol) (symbol-function symbol)))
         (report nil))
    (unwind-protect
         (progn
           (setf (symbol-function symbol)
                 (lambda (read-code)
                   (setf report
                         (coerce (loop :for code := (funcall read-code)
                                       :collect (code-char code)
                                       :until (= code #.(char-code #\M)))
                                 'string))
                   :mouse-event))
           (call-with-input
            (format nil "~C[<0;12;4Mx" #\Escape)
            (lambda ()
              (ok (eq :mouse-event (next-event)))
              (ok (equal "0;12;4M" report))
              (ok (lem:match-key (next-event) :sym "x")))))
      (if old-function
          (setf (symbol-function symbol) old-function)
          (fmakunbound symbol))
      (unless existing (delete-package package)))))

(deftest ordinary-key-and-escape-sequences-still-work
  (call-with-input
   (format nil "x~C[1;5A" #\Escape)
   (lambda ()
     (ok (lem:match-key (next-event) :sym "x"))
     (ok (lem:match-key (next-event) :sym "Up" :ctrl t)))))
