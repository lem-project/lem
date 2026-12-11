(in-package :lem-core)

(define-editor-variable highlight-line t)
(define-editor-variable highlight-line-color nil)

(defun highlight-line-color ()
  (alexandria:if-let ((color (variable-value 'highlight-line-color)))
    color
    (guess-highlight-line-color)))

(defun guess-highlight-line-color ()
  (when (background-color)
    (highlight-line-color-for (background-color))))

(defun highlight-line-color-for (background)
  "The color the current line is highlighted in on BACKGROUND, a color
name or #RRGGBB string, as a #RRGGBB string: a shade darker on a light
background, and lighter on a dark one, where a darker shade would not show
(on black at all)."
  (let ((color (parse-color background)))
    (multiple-value-bind (h s v)
        (rgb-to-hsv color)
      (multiple-value-bind (r g b)
          (hsv-to-rgb h
                      s
                      (if (light-color-p color)
                          (max 0 (- v 2))
                          (min 100 (+ v 7))))
        (color-to-hex-string (make-color r g b))))))
