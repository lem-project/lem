(defpackage :lem-stele/tests/view
  (:use :cl :rove)
  (:local-nicknames (:display :lem-core/display)
                    (:view :lem-stele/view)))
(in-package :lem-stele/tests/view)

(defun make-test-view (&key (width 20) (height 3))
  (make-instance 'view:view
                 :window nil :kind :tile :x 0 :y 0 :width width :height height
                 :use-modeline t :border nil :border-shape nil
                 :lines (make-array height :initial-element '())))

(defun text (string &optional attribute)
  (make-instance 'display:text-object :string string :attribute attribute :type :latin))

(defun row-text (runs)
  (mapcar (lambda (run) (list (view:run-column run) (view:run-width run) (view:run-string run)))
          runs))

(deftest render-line-places-objects-on-cells
  (let ((view (make-test-view)))
    (view:render-line view 0 1 (list (text "ab") (text "あい") (text "c")))
    (ok (equal '((0 20 nil) (0 2 "ab") (2 4 "あい") (6 1 "c"))
               (row-text (aref (view:view-lines view) 1))))
    (ok (null (aref (view:view-lines view) 0)))))

(deftest render-line-keeps-what-is-left-of-x
  (let ((view (make-test-view)))
    (view:render-line view 0 0 (list (text "abc")))
    (view:render-line view 5 0 (list (text "z")))
    (ok (equal '((0 20 nil) (0 3 "abc") (5 15 nil) (5 1 "z"))
               (row-text (aref (view:view-lines view) 0))))))

(deftest render-line-outside-the-view-is-ignored
  (let ((view (make-test-view :height 2)))
    (view:render-line view 0 2 (list (text "x")))
    (ok (every #'null (view:view-lines view)))))

(deftest colors-of-attributes
  (let ((red (lem:make-color 255 0 0))
        (blue (lem:make-color 0 0 255)))
    (multiple-value-bind (foreground background) (view:attribute-colors nil)
      (ok (eq :foreground foreground))
      (ok (eq :background background)))
    (multiple-value-bind (foreground background)
        (view:attribute-colors (lem:make-attribute :foreground "#ff0000"))
      (ok (equalp red foreground))
      (ok (eq :background background)))
    (multiple-value-bind (foreground background)
        (view:attribute-colors (lem:make-attribute :foreground "#ff0000" :background "#0000ff"
                                                   :reverse t))
      (ok (equalp blue foreground))
      (ok (equalp red background)))))

(deftest modeline-right-objects-end-at-the-right-edge
  (let ((view (make-test-view :width 10)))
    (view:render-modeline view (list (text "L")) (list (text "RR")) nil)
    (ok (equal '((0 10 nil) (0 1 "L") (8 2 "RR"))
               (row-text (view:view-modeline view))))))

(deftest clear-to-end-of-view
  (let ((view (make-test-view :height 3)))
    (view:render-line view 0 0 (list (text "keep")))
    (view:clear-to-end-of-view view 1)
    (ok (equal '((0 20 nil) (0 4 "keep")) (row-text (aref (view:view-lines view) 0))))
    (ok (equal '((0 20 nil)) (row-text (aref (view:view-lines view) 2))))))

(deftest resize-keeps-rows
  (let ((view (make-test-view :height 2)))
    (view:render-line view 0 0 (list (text "a")))
    (view:resize-view view 30 4)
    (ok (= 4 (length (view:view-lines view))))
    (ok (equal '((0 20 nil) (0 1 "a")) (row-text (aref (view:view-lines view) 0))))))

(deftest the-cursor-is-where-it-was-drawn
  (let ((view (make-test-view))
        (cursor (lem:make-attribute :background "#ffffff")))
    (lem-core:set-cursor-attribute cursor)
    (ok (null (view:view-cursor view)))
    (view:render-line view 0 2 (list (text "abc") (text "d" cursor) (text "e")))
    (ok (equal '(3 . 2) (view:view-cursor view)))
    (let ((run (find-if #'view:run-cursor (aref (view:view-lines view) 2))))
      ;; a box cursor: the glyph in the background, over the cursor's color
      (ok (eq :background (view:run-foreground run)))
      (ok (equalp (lem:make-color 255 255 255) (view:run-background run))))))

(deftest larger-text-takes-more-cells-and-rows
  (let ((big (lem:make-attribute :plist '(:scale 2)))
        (mid (lem:make-attribute :plist '(:scale 1.5))))
    (ok (= 6 (view:object-width (text "abc" big))))
    (ok (= 2 (view:object-height (text "abc" big))))
    ;; (not rounded: the text after it stays where Lem puts it)
    (ok (= 9/2 (view:object-width (text "abc" mid))))
    (ok (= 2 (view:object-height (text "abc" mid))))
    (ok (= 3 (view:object-width (text "abc"))))
    (ok (= 1 (view:object-height (text "abc"))))))

(deftest render-line-keeps-the-rows-a-row-takes
  (let ((view (make-test-view :height 4))
        (big (lem:make-attribute :plist '(:scale 2))))
    (view:render-line view 0 1 (list (text "ab" big) (text "c")) 2)
    (ok (equalp #(1 2 1 1) (view:view-heights view)))
    (let ((runs (aref (view:view-lines view) 1)))
      (ok (equal '((0 20 nil) (0 4 "ab") (4 1 "c")) (row-text runs)))
      (ok (eql 2 (view:run-scale (second runs))))
      (ok (null (view:run-scale (third runs)))))
    (view:clear-to-end-of-view view 1)
    (ok (equalp #(1 1 1 1) (view:view-heights view)))))

(deftest italic-and-struck-text
  (let* ((view (make-test-view))
         (attribute (lem:make-attribute :foreground "#ff0000" :italic t :strikethrough t)))
    (view:render-line view 0 0 (list (text "x" attribute)))
    (let ((run (second (aref (view:view-lines view) 0))))
      (ok (view:run-italic run))
      ;; the line through the text has its color
      (ok (equalp (lem:make-color 255 0 0) (view:run-strike run))))))

(deftest an-image-takes-the-cells-of-its-attribute
  (let* ((view (make-test-view))
         (image (view:make-image nil 100 50))
         (object (make-instance 'display:image-object
                                :image image :width 5/2 :height 3/2 :attribute nil)))
    (ok (= 5/2 (view:object-width object)))
    (ok (= 2 (view:object-height object)))
    (view:render-line view 0 0 (list object (text "z")) 2)
    (let ((runs (aref (view:view-lines view) 0)))
      (ok (eq image (view:run-image (second runs))))
      (ok (= 3/2 (view:run-height (second runs))))
      (ok (= 5/2 (view:run-column (third runs)))))))
