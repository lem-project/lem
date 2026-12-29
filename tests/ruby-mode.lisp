(defpackage :lem-tests/ruby-mode
  (:use :cl :rove :lem)
  (:import-from :lem-fake-interface :with-fake-interface)
  (:import-from :lem-ruby-mode :ruby-mode))
(in-package :lem-tests/ruby-mode)

(defun tab-on-ruby-line (text line column)
  (with-current-buffers ()
    (with-fake-interface ()
      (ruby-mode)
      (let ((point (current-point)))
        (insert-string point text)
        (move-to-line point line)
        (line-offset point 0 column)
        (execute-key-sequence (list (make-key :sym "Tab")))
        (line-string point)))))

(deftest indent-block-end
  (testing "Tab at the start of end works without a final newline"
    (ok (string= "end" (tab-on-ruby-line (format nil "def foo~%  x = 1~%end") 3 0))))
  (testing "Tab inside end keeps the keyword intact"
    (ok (string= "end" (tab-on-ruby-line (format nil "def foo~%  x = 1~%end~%") 3 2))))
  (testing "end closes an empty block"
    (ok (string= "end" (tab-on-ruby-line (format nil "def foo~%  end") 2 0))))
  (testing "a nested end keeps the outer block's indentation"
    (let ((text (format nil "def foo~%  if x~%    work~%    end")))
      (ok (string= "  end" (tab-on-ruby-line text 4 5)))))
  (testing "a closing parenthesis in a string preserves the first indent"
    (let ((text (format nil "def foo~%puts \")\"~%end")))
      (ok (string= "  puts \")\"" (tab-on-ruby-line text 2 0))))))
