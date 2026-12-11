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
