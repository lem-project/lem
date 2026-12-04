(defpackage :lem-stele/keyboard
  (:use :cl)
  (:export :key-event-to-key
           :text-to-keys))
(in-package :lem-stele/keyboard)

(defparameter *special-key-names*
  '((:return . "Return")
    (:escape . "Escape")
    (:backspace . "Backspace")
    (:tab . "Tab")
    (:space . "Space")
    (:delete . "Delete")
    (:insert . "Insert")
    (:left . "Left")
    (:right . "Right")
    (:up . "Up")
    (:down . "Down")
    (:home . "Home")
    (:end . "End")
    (:page-up . "PageUp")
    (:page-down . "PageDown"))
  "The names Lem gives the keys that Clairn names by these keywords and that
type no character (Space types one, but is a key of its own in Lem).")

(defparameter *shift-layout*
  '((#\1 . #\!) (#\2 . #\@) (#\3 . #\#) (#\4 . #\$) (#\5 . #\%)
    (#\6 . #\^) (#\7 . #\&) (#\8 . #\*) (#\9 . #\() (#\0 . #\))
    (#\- . #\_) (#\= . #\+) (#\` . #\~) (#\[ . #\{) (#\] . #\})
    (#\\ . #\|) (#\; . #\:) (#\' . #\") (#\, . #\<) (#\. . #\>)
    (#\/ . #\?))
  "The character Shift makes of each key of a US keyboard.  Clairn names a
key by its character without Shift (M-< comes as , with Shift), and Lem's
key is the shifted character.")

(defun function-key-name (name)
  "Return \"F1\" to \"F24\" for the keywords :F1 to :F24, or NIL."
  (let ((string (symbol-name name)))
    (and (< 1 (length string) 4)
         (char= #\F (char string 0))
         (every #'digit-char-p (subseq string 1))
         string)))

(defun special-key-name (name)
  "Return the name Lem gives the key Clairn names NAME, when it is not a key
that types a character, or NIL."
  (or (cdr (assoc name *special-key-names*))
      (function-key-name name)))

(defun shift-character (character)
  "Return the character Shift makes of the key that types CHARACTER, or NIL
when the layout does not say."
  (if (alpha-char-p character)
      (char-upcase character)
      (cdr (assoc character *shift-layout*))))

(defun character-key (character ctrl meta shift)
  "Return the Lem key of the key that types CHARACTER, pressed with CTRL,
META and SHIFT.  A shifted character is its own key (C-S-a is C-A), as the
other frontends make it."
  (let ((shifted (and shift (shift-character character))))
    (lem:make-key :ctrl ctrl
                  :meta meta
                  :shift (and shift (null shifted))
                  :sym (string (or shifted character)))))

(defun key-event-to-key (name ctrl alt shift)
  "Return the Lem key of Clairn's key event (:key NAME CTRL ALT SHIFT), or
NIL when the key types a character that comes as text after it (a key
without Ctrl and Alt: the text, which an input method may give, is what is
typed).  Alt is Meta."
  (let ((special (special-key-name name)))
    (cond ((and special
                (or ctrl alt (string/= special "Space")))
           (lem:make-key :ctrl ctrl :meta alt :shift shift :sym special))
          (special nil)
          ((and (or ctrl alt)
                (= 1 (length (symbol-name name))))
           (character-key (char-downcase (char (symbol-name name) 0)) ctrl alt shift))
          (t nil))))

(defun text-to-keys (text)
  "Return the Lem keys that type TEXT, one for each character (a space is
the key Space), leaving out control characters."
  (loop :for character :across text
        :when (char= character #\Space)
          :collect (lem:make-key :sym "Space")
        :else :when (graphic-char-p character)
                :collect (lem:make-key :sym (string character))))
