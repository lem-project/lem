(defpackage :lem-sdl3/ui-editor-style
  (:use :cl)
  (:local-nicknames (:display :lem-sdl3/display)
                    (:theme :lem-sdl3/ui-theme))
  (:export :style-line-numbers
           :style-current-line)
  (:documentation "The editor's own text dressed to match the chrome, as Zed
draws its editor: line numbers shown, faint on the editor's background with
the current line's brighter, rather than on a column of their own, and the
current line on a band a shade lighter than the rest."))
(in-package :lem-sdl3/ui-editor-style)

(defvar *current-line-color* nil
  "The color style-current-line last gave the current line, so it changes
only a color of its own, never one set in an init file.")

(defun style-line-numbers (display)
  "Color the line numbers from DISPLAY's chrome colors: faint, the current
one in the text's color, both on the editor's background."
  (let ((colors (theme:theme-colors display)))
    (flet ((hex (name) (lem:color-to-hex-string (theme:color colors name))))
      (lem:set-attribute 'lem/line-numbers:line-numbers-attribute
                         :foreground (hex :faint) :background nil)
      (lem:set-attribute 'lem/line-numbers:active-line-number-attribute
                         :foreground (hex :text) :background nil))))

(defun style-current-line (display)
  "Give the current line a band a shade off DISPLAY's background, when the
theme names no background for Lem to derive one from and no color was set
for it."
  (let ((current (lem:variable-value 'lem:highlight-line-color :global)))
    (when (or (null current) (equal current *current-line-color*))
      (setf *current-line-color*
            (and (null (lem:background-color))
                 (lem:color-to-hex-string
                  (theme:mix (display:display-background-color display)
                             (display:display-foreground-color display)
                             0.07)))
            (lem:variable-value 'lem:highlight-line-color :global)
            *current-line-color*))))

(defun restyle ()
  (alexandria:when-let ((display (display:current-display)))
    (style-line-numbers display)
    (style-current-line display)))

(lem:add-hook lem:*after-load-theme-hook* 'restyle)

(lem:add-hook lem:*after-init-hook*
              (lambda ()
                (when (display:current-display)
                  (restyle)
                  (when (lem:config :sdl3-line-numbers t)
                    (setf (lem:variable-value 'lem/line-numbers:line-numbers :global) t)))))
