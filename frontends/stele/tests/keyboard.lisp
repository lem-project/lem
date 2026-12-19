(defpackage :lem-stele/tests/keyboard
  (:use :cl :rove)
  (:local-nicknames (:keyboard :lem-stele/keyboard)))
(in-package :lem-stele/tests/keyboard)

(defun key-string (name &key ctrl alt shift)
  (let ((key (keyboard:key-event-to-key name ctrl alt shift)))
    (and key (princ-to-string key))))

(deftest special-keys
  (ok (equal "Return" (key-string :return)))
  (ok (equal "Escape" (key-string :escape)))
  (ok (equal "PageDown" (key-string :page-down)))
  (ok (equal "F5" (key-string :f5)))
  (ok (equal "C-Left" (key-string :left :ctrl t)))
  (ok (equal "M-Backspace" (key-string :backspace :alt t)))
  (ok (equal "Shift-Up" (key-string :up :shift t))))

(deftest space-is-typed-as-text-unless-modified
  (ng (key-string :space))
  (ok (equal "C-Space" (key-string :space :ctrl t))))

(deftest character-keys-need-ctrl-or-alt
  (ng (key-string :a))
  (ng (key-string :a :shift t))
  (ok (equal "C-a" (key-string :a :ctrl t)))
  (ok (equal "M-x" (key-string :x :alt t)))
  (ok (equal "M-C-f" (key-string :f :ctrl t :alt t)))
  (ok (equal "C-/" (key-string :/ :ctrl t))))

(deftest shifted-character-keys
  (ok (equal "C-A" (key-string :a :ctrl t :shift t)))
  (ok (equal "M-<" (key-string :|,| :alt t :shift t)))
  (ok (equal "M->" (key-string :|.| :alt t :shift t)))
  (ok (equal "C-%" (key-string :|5| :ctrl t :shift t))))

(deftest unknown-keys
  (ng (key-string :caps-lock))
  (ng (key-string :caps-lock :ctrl t)))

(deftest text-to-keys
  (ok (equal '("a" "Space" "B")
             (mapcar #'princ-to-string (keyboard:text-to-keys "a B"))))
  (ok (equal '("あ") (mapcar #'princ-to-string (keyboard:text-to-keys "あ"))))
  (ok (null (keyboard:text-to-keys (string #\Bel)))))
