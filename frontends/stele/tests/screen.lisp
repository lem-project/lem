(defpackage :lem-stele/tests/screen
  (:use :cl :rove)
  (:local-nicknames (:screen :lem-stele/screen)))
(in-package :lem-stele/tests/screen)

;;; Where the cells, the widgets and the modeline bars are on the page.
;;; The functions are internal to the screen; they need no window (the
;;; size of a cell is set here as the fonts would set it).

(defparameter *cell-width* 9)
(defparameter *cell-height* 28)

(defun make-test-screen (width height)
  "A screen of a WIDTH x HEIGHT px window, its cells *CELL-WIDTH* x *CELL-HEIGHT*."
  (let ((screen (screen:make-screen (lambda ()))))
    (setf (screen::screen-cell-width screen) *cell-width*
          (screen::screen-cell-height screen) *cell-height*)
    (multiple-value-bind (columns rows extra) (screen::grid-size screen width height)
      (setf (screen:screen-columns screen) columns
            (screen:screen-rows screen) rows
            (screen::screen-extra screen) extra))
    screen))

(defun margin-x () (car screen::*margin*))
(defun margin-y () (cdr screen::*margin*))

(defun tile (id x y width height &key (kind :tile) (use-modeline t) border)
  (screen:make-snapshot :id id :kind kind :x x :y y :width width :height height
                        :use-modeline use-modeline :border border
                        :lines (make-array height :initial-element '())))

(deftest grid-size-counts-whole-cells-and-the-px-left-over
  (let ((screen (make-test-screen 1000 700)))
    (multiple-value-bind (columns rows extra) (screen::grid-size screen 1000 700)
      (ok (= (floor (- 1000 (* 2 (margin-x))) *cell-width*) columns))
      (ok (= (floor (- 700 (* 2 (margin-y))) *cell-height*) rows))
      (ok (= (- 1000 (* 2 (margin-x)) (* columns *cell-width*)) (car extra)))
      (ok (= (- 700 (* 2 (margin-y)) (* rows *cell-height*)) (cdr extra)))
      (ok (integerp (car extra)))
      (ok (integerp (cdr extra))))))

(deftest grid-size-of-a-tiny-window-is-one-cell
  (let ((screen (make-test-screen 5 5)))
    (multiple-value-bind (columns rows extra) (screen::grid-size screen 5 5)
      (ok (= 1 columns))
      (ok (= 1 rows))
      (ok (equal '(0 . 0) extra)))))

(deftest the-display-reaches-the-margins
  (dolist (size '((1000 700) (1354 700) (800 611) (640 480.5d0)))
    (destructuring-bind (width height) size
      (let* ((screen (make-test-screen width height))
             (rows (screen:screen-rows screen))
             (columns (screen:screen-columns screen)))
        (ok (= (margin-y) (screen::cell-y screen 0)))
        (ok (= (- (floor height) (margin-y)) (screen::row-bottom screen (1- rows)))
            (format nil "the last row ends at the bottom margin of ~A" size))
        (ok (= (margin-x) (screen::cell-x screen 0)))
        (ok (= (- (floor width) (margin-x)) (screen::cell-x screen columns))
            (format nil "the last column ends at the right margin of ~A" size))))))

(deftest rows-share-the-px-left-over
  (let* ((screen (make-test-screen 1000 700))
         (rows (screen:screen-rows screen))
         (heights (loop :for row :below rows
                        :collect (- (screen::row-bottom screen row) (screen::cell-y screen row)))))
    (ok (every (lambda (height) (<= *cell-height* height (1+ *cell-height*))) heights))
    (ok (= (+ (* rows *cell-height*) (cdr (screen::screen-extra screen)))
           (reduce #'+ heights)))))

(deftest pixel-cell-is-the-cell-under-the-px
  (let* ((screen (make-test-screen 1000 700))
         (rows (screen:screen-rows screen))
         (columns (screen:screen-columns screen)))
    (loop :for row :below rows
          :do (ok (= row (cdr (screen::pixel-cell screen 100 (screen::cell-y screen row)))))
              (ok (= row (cdr (screen::pixel-cell screen 100 (1- (screen::row-bottom screen row)))))))
    (ok (equal '(0 . 0) (screen::pixel-cell screen 0 0))
        "the margins above and on the left belong to the first cell")
    (ok (equal (cons (1- columns) (1- rows)) (screen::pixel-cell screen 999 699))
        "the margins below and on the right belong to the last cell")))

(deftest a-modeline-bar-reaches-the-window-edges
  (let* ((screen (make-test-screen 1000 700))
         (columns (screen:screen-columns screen))
         (rows (screen:screen-rows screen))
         (snapshot (tile :a 0 1 columns (- rows 2))))
    (destructuring-bind (id left top width height kind radii)
        (screen::modeline-box screen snapshot t)
      (ok (equal '(:a . :modeline) id))
      (ok (= 0 left))
      (ok (= 1000 (+ left width)))
      (ok (= (screen::cell-y screen (1- rows)) top))
      (ok (= (- 700 (margin-y)) (+ top height)))
      (ok (eq :modeline-current kind))
      (ok (equal '(0 0 0 0) radii) "square where it meets the window's edges"))))

(deftest side-by-side-modeline-bars-meet-at-the-line-between
  (let* ((screen (make-test-screen 1000 700))
         (columns (screen:screen-columns screen))
         (half (floor columns 2))
         (left-window (tile :left 0 1 half 10))
         ;; the column between them is the line, which the right window draws
         (right-window (tile :right (1+ half) 1 (- columns half 1) 10))
         (line (screen::separator-x screen half)))
    (destructuring-bind (id left top width height kind radii)
        (screen::modeline-box screen left-window nil)
      (declare (ignore id top height))
      (ok (= 0 left))
      (ok (= line (+ left width)))
      (ok (eq :modeline kind))
      (ok (equal (list 0 screen::*modeline-radius* screen::*modeline-radius* 0) radii)))
    (destructuring-bind (id left top width height kind radii)
        (screen::modeline-box screen right-window nil)
      (declare (ignore id top height kind))
      (ok (= (1+ line) left) "the line stays visible")
      (ok (= 1000 (+ left width)))
      (ok (equal (list screen::*modeline-radius* 0 0 screen::*modeline-radius*) radii)))))

(deftest the-modelines-are-above-the-windows-and-below-the-floating-ones
  (let* ((screen (make-test-screen 1000 700))
         (frame (screen:make-frame
                 :snapshots (list (tile :top 0 1 50 10)
                                  (tile :bottom 0 12 50 10)
                                  (tile :popup 5 5 20 3 :kind :floating :use-modeline nil
                                                        :border 1))
                 :current :bottom)))
    (ok (equal '(:top :bottom (:top . :modeline) (:bottom . :modeline) :popup)
               (mapcar (lambda (pair) (first (car pair)))
                       (screen::frame-boxes screen frame))))))

(deftest a-floating-window-with-a-border-keeps-its-modeline
  (let* ((screen (make-test-screen 1000 700))
         (card (tile :card 5 5 20 3 :kind :floating :border 1))
         (frame (screen:make-frame :snapshots (list card) :current :card)))
    (ok (not (screen::own-modeline-p card)))
    (ok (equal '(:card)
               (mapcar (lambda (pair) (first (car pair)))
                       (screen::frame-boxes screen frame))))
    (destructuring-bind (id left top width height kind) (screen::snapshot-box screen card)
      (declare (ignore id kind))
      (ok (< left (screen::cell-x screen 5)) "its border is outside its cells")
      (ok (< top (screen::cell-y screen 5)))
      (ok (< (screen::cell-x screen 25) (+ left width)))
      (ok (< (screen::cell-y screen 9) (+ top height))))))
