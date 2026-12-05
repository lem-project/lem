(defpackage :lem-stele/tests/markdown
  (:use :cl :rove)
  (:local-nicknames (:markdown :lem-stele/markdown)))
(in-package :lem-stele/tests/markdown)

;;; The parts of markdown-live-mode that need no buffer: they are internal
;;; to the mode, reached with :: on purpose (white-box tests).

(deftest a-click-lands-on-the-character-drawn-there
  ;; "# Hi": the marks hidden (0 columns), H and i twice as wide
  (let ((widths #(0 0 2 2)))
    (ok (equal '(2 t) (multiple-value-list (markdown::position-in-line widths 0 1/2))))
    (ok (equal '(3 t) (multiple-value-list (markdown::position-in-line widths 0 5/2))))
    ;; past the end of the line
    (ok (equal '(4 nil) (multiple-value-list (markdown::position-in-line widths 0 9/2))))
    ;; from the middle of a wrapped line
    (ok (equal '(3 t) (multiple-value-list (markdown::position-in-line widths 3 1/2))))))

(deftest a-line-wraps-to-the-width-of-the-window
  ;; (Lem keeps the last column of a window for the mark of a wrapped line)
  (ok (= 1 (markdown::wrapped-rows 0 10)))
  (ok (= 1 (markdown::wrapped-rows 9 10)))
  (ok (= 2 (markdown::wrapped-rows 10 10))))

(deftest code-blocks-open-and-close-with-their-fence
  (ok (equal "```" (markdown::fence-line nil "```lisp")))
  (ok (equal "~~~~" (markdown::fence-line nil "~~~~")))
  (ok (null (markdown::fence-line nil "``")))
  ;; a ``` in a block of ```` is a line of the block
  (ok (null (markdown::fence-line "````" "```")))
  (ok (equal "````" (markdown::fence-line "````" "````"))))

(deftest the-cells-of-a-table-row
  (ok (equal '((1 . 4) (5 . 10)) (markdown::table-cells "| a | bcd |")))
  (ok (equal '(2 . 3) (markdown::cell-text "| a | bcd |" '(1 . 4))))
  ;; as wide as it reads: the marks of code and emphasis hidden
  (ok (= 4 (markdown::rendered-width "`ab` **c**"))))
