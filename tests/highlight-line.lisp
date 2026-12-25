(defpackage :lem-tests/highlight-line
  (:use :cl :rove))
(in-package :lem-tests/highlight-line)

(defun brightness (string)
  (let ((color (lem:parse-color string)))
    (+ (lem:color-red color) (lem:color-green color) (lem:color-blue color))))

(deftest the-current-line-shows-on-any-background
  (ok (< (brightness "#000000") (brightness (lem-core::highlight-line-color-for "#000000")))
      "lighter on black, where darker cannot show")
  (ok (< (brightness "#282c33") (brightness (lem-core::highlight-line-color-for "#282c33")))
      "lighter on a dark theme")
  (ok (> (brightness "#fafafa") (brightness (lem-core::highlight-line-color-for "#fafafa")))
      "darker on a light theme"))
