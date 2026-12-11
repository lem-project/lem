(defpackage :lem-sdl3/tests/ui-layout
  (:use :cl :rove)
  (:local-nicknames (:ui :lem-sdl3/ui-layout)))
(in-package :lem-sdl3/tests/ui-layout)

(defun measure (string font)
  "Ten pixels a character, twenty high, in any font."
  (declare (ignore font))
  (values (* 10 (length string)) 20))

(defun box (element)
  (multiple-value-list (ui:element-box element)))

(defun lay-out (root &key (width 400) (height 100))
  (ui:layout root 0 0 width height #'measure))

(deftest fit-wraps-the-contents
  (let* ((a (ui:text-element "abc"))
         (b (ui:text-element "de"))
         (row (ui:element :padding 5 :gap 4 :children (list a b))))
    (lay-out row)
    (ok (equal (box row) '(0 0 64 30)) "padding, the texts and the gap")
    (ok (equal (box a) '(5 5 30 20)))
    (ok (equal (box b) '(39 5 20 20)))))

(deftest columns-stack-and-take-the-widest
  (let* ((a (ui:text-element "abcd"))
         (b (ui:text-element "e"))
         (column (ui:element :direction :column :gap 2 :children (list a b))))
    (lay-out column)
    (ok (equal (box column) '(0 0 40 42)))
    (ok (equal (box b) '(0 22 10 20)))))

(deftest fixed-and-percent-sizes
  (let* ((fixed (ui:element :width 50 :height 10))
         (part (ui:element :width '(:percent 1/4) :height 10))
         (row (ui:element :width :grow :padding '(0 10) :children (list fixed part))))
    (lay-out row)
    (ok (equal (box fixed) '(10 0 50 10)))
    (ok (equal (box part) '(60 0 95 10)) "a quarter of the inside, 380 pixels")))

(deftest grow-fills-the-room-smallest-first
  (let* ((label (ui:text-element "abcdef"))
         (small (ui:element :width :grow))
         (big (ui:element :width :grow :children (list (ui:text-element "abcdefghij"))))
         (row (ui:element :width 300 :children (list label small big))))
    (lay-out row)
    ;; 300 - 60 = 240 to share: SMALL grows to 100, then both to 120.
    (ok (equal (box small) '(60 0 120 0)))
    (ok (equal (box big) '(180 0 120 20))))
  (let* ((spacer (ui:element :width :grow))
         (right (ui:text-element "ab"))
         (row (ui:element :width :grow :children (list (ui:text-element "a") spacer right))))
    (lay-out row)
    (ok (equal (box right) '(380 0 20 20)) "a spacer pushes the rest to the end")))

(deftest grow-across-fills-the-parent
  (let* ((child (ui:element :height :grow))
         (row (ui:element :height 60 :padding 5 :children (list child))))
    (lay-out row)
    (ok (equal (box child) '(5 5 0 50)))))

(deftest alignment
  (let* ((text (ui:text-element "ab"))
         (row (ui:element :width 100 :height 40 :align-x :center :align-y :end
                          :children (list text))))
    (lay-out row)
    (ok (equal (box text) '(40 20 20 20))))
  (let* ((text (ui:text-element "ab"))
         (column (ui:element :direction :column :width 100 :height 40 :align-x :end
                             :align-y :center :children (list text))))
    (lay-out column)
    (ok (equal (box text) '(80 10 20 20)))))

(deftest floating-elements-leave-the-flow
  (let* ((dialog (ui:element :id :dialog :width 200 :height 50
                             :floating '(:attach :center) :background :white))
         (badge (ui:element :width 10 :height 10 :background :red
                            :floating '(:attach :top-right :offset-x 5)))
         (text (ui:text-element "abc" :color :black))
         (root (ui:element :width :grow :height :grow :background :gray
                           :children (list dialog text badge))))
    (let ((commands (lay-out root)))
      (ok (equal (box text) '(0 0 30 20)) "the text flows as if they were not there")
      (ok (equal (box dialog) '(100 25 200 50)) "centred on its parent")
      (ok (equal (box badge) '(395 0 10 10)) "its corner on its parent's, offset")
      (ok (equal (mapcar #'ui:command-kind commands) '(:rectangle :text :rectangle :rectangle))
          "drawn after the rest")
      (ok (eq (ui:command-element (third commands)) dialog) "in order"))))

(deftest commands-clip-and-border
  (let* ((text (ui:text-element "abc"))
         (panel (ui:element :clip t :border-color :black :border-width 1 :background :white
                            :children (list text))))
    (ok (equal (mapcar #'ui:command-kind (lay-out panel))
               '(:rectangle :scissor-start :text :scissor-end :border))
        "the border over the contents, outside the clip")))

(deftest boxes-meet-without-gaps
  (let* ((thirds (loop :repeat 3 :collect (ui:element :width :grow)))
         (row (ui:element :width 100 :children thirds)))
    (lay-out row)
    (ok (equal (mapcar (lambda (child) (first (box child))) thirds) '(0 33 67)))
    (ok (= 100 (reduce #'+ thirds :key (lambda (child) (third (box child))))))))

(deftest element-at-finds-the-innermost-with-an-id
  (let* ((button (ui:element :id :button :padding 5
                             :children (list (ui:text-element "ok"))))
         (badge (ui:element :id :badge :width 10 :height 10
                            :floating '(:attach :top-left)))
         (bar (ui:element :id :bar :width :grow :height 40 :padding 10
                          :children (list button badge))))
    (lay-out bar)
    (ok (eq bar (ui:element-at bar 300 20)) "the bar around the button")
    (ok (eq button (ui:element-at bar 20 20)) "the button, through its text with no id")
    (ok (eq badge (ui:element-at bar 5 5)) "a floating element over the rest")
    (ok (null (ui:element-at bar 450 20)) "nothing outside")))
