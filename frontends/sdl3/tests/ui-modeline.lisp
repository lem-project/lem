(defpackage :lem-sdl3/tests/ui-modeline
  (:use :cl :rove)
  (:local-nicknames (:modeline :lem-sdl3/ui-modeline)))
(in-package :lem-sdl3/tests/ui-modeline)

(defun foreground (attribute)
  (lem:attribute-foreground (lem:ensure-attribute attribute)))

(deftest lem-s-modeline-attributes-merge-as-lem-s-do
  (let* ((under (lem:make-attribute :foreground "#111111" :background "#222222"))
         (merged (lem-sdl3/ui-modeline::merge-attributes under 'lem:modeline-name-attribute)))
    (ok (equal (foreground 'lem:modeline-name-attribute) (lem:attribute-foreground merged))
        "the element's foreground wins")
    (ok (equal "#222222" (lem:attribute-background merged))
        "the modeline's background stays under it"))
  (let ((under (lem:make-attribute :foreground "#111111")))
    (ok (eq under (lem-sdl3/ui-modeline::merge-attributes under nil))
        "no attribute leaves it as it was")))

(deftest reversed-attributes-swap-their-colors
  (let ((attribute (lem:make-attribute :foreground "#ff0000" :background "#0000ff"
                                       :reverse t)))
    (multiple-value-bind (foreground background)
        (lem-sdl3/ui-modeline::attribute-colors attribute)
      (ok (lem:color-equal (lem:parse-color "#0000ff") foreground))
      (ok (lem:color-equal (lem:parse-color "#ff0000") background)))))

(deftest the-status-bar-leaves-out-what-the-chrome-shows
  (flet ((item (element) (list "x" element :left nil)))
    (let ((items (mapcar #'item '(lem:modeline-write-info lem:modeline-name
                                  lem:modeline-major-mode lem:modeline-minor-modes
                                  lem:modeline-position lem:modeline-posline
                                  some-status-element))))
      (ok (equal '(lem:modeline-minor-modes some-status-element)
                 (mapcar #'second (lem-sdl3/ui-modeline::status-items items nil)))
          "the name, mode, position and modified mark are shown elsewhere")
      (ok (equal '(lem:modeline-write-info lem:modeline-minor-modes some-status-element)
                 (mapcar #'second (lem-sdl3/ui-modeline::status-items items t)))
          "the lock of a read-only buffer stays"))))

(deftest the-modeline-s-items-sit-between-the-status-bar-s-own
  (let ((items lem-sdl3/ui-statusbar:*statusbar-items*))
    (ok (find 'lem-sdl3/ui-modeline::modeline-left items :key #'second))
    (ok (< (position 'lem-sdl3/ui-modeline::modeline-right items :key #'second)
           (position 'lem-sdl3/ui-statusbar::cursor-position items :key #'second))
        "the modeline's right items come before the cursor position")
    (ok (= 1 (count 'lem-sdl3/ui-modeline::modeline-left items :key #'second)))))

(deftest status-items-take-the-status-bar-s-colours-for-the-modeline-s
  (multiple-value-bind (foreground background)
      (lem-sdl3/ui-modeline::attribute-colors (lem:ensure-attribute 'lem:modeline))
    (let* ((muted (lem:make-color 1 2 3))
           (surface (lem:make-color 4 5 6))
           (colors (list :muted muted :surface surface))
           (plain (lem-sdl3/ui-modeline::status-item
                   (list "x" 'e :left (lem:make-attribute :foreground foreground
                                                          :background background))
                   colors))
           (own (lem-sdl3/ui-modeline::status-item
                 (list "x" 'e :left (lem:make-attribute :foreground "#ff0000"
                                                        :background "#00ff00"))
                 colors)))
      (ok (lem:color-equal muted (lem:attribute-foreground-color (fourth plain)))
          "the modeline's text colour becomes the status bar's")
      (ok (lem:color-equal surface (lem:attribute-background-color (fourth plain)))
          "and its background the bar's, so it is no badge")
      (ok (lem:color-equal (lem:parse-color "#00ff00")
                           (lem:attribute-background-color (fourth own)))
          "a colour of the element's own stays"))))

(deftest two-spaces-part-an-element-s-text
  (ok (equal '("LEM-CORE" "sbcl:SELF")
             (lem-sdl3/ui-modeline::text-parts "  LEM-CORE  sbcl:SELF ")))
  (ok (equal '("Line numbers") (lem-sdl3/ui-modeline::text-parts "Line numbers"))
      "one space keeps the words together")
  (ok (equal '("a" "b") (lem-sdl3/ui-modeline::text-parts "a     b")))
  (ok (null (lem-sdl3/ui-modeline::text-parts "   "))))
