(defpackage :lem-sdl3/ui-theme
  (:use :cl)
  (:local-nicknames (:display :lem-sdl3/display)
                    (:ui :lem-sdl3/ui-layout)
                    (:ui-surface :lem-sdl3/ui-surface))
  (:export :mix
           :theme-colors
           :color
           :ghost-button
           :icon-button
           :icon-text
           :divider
           :hairline)
  (:documentation "The look the SDL3 frontend's chrome shares, after Zed's:
colours derived from the editor's theme, ghost buttons that show a frame
only under the pointer, dividers and hairlines."))
(in-package :lem-sdl3/ui-theme)

(defun mix (from to amount)
  "The lem color AMOUNT (0 to 1) of the way from FROM to TO."
  (flet ((channel (reader)
           (round (+ (funcall reader from)
                     (* amount (- (funcall reader to) (funcall reader from)))))))
    (lem:make-color (channel #'lem:color-red)
                    (channel #'lem:color-green)
                    (channel #'lem:color-blue))))

(defun attribute-color (attribute fallback)
  "The foreground colour of the theme's ATTRIBUTE, or FALLBACK."
  (or (ignore-errors
       (alexandria:when-let ((attribute (lem:ensure-attribute attribute nil)))
         (lem:parse-color (lem:attribute-foreground attribute))))
      fallback))

(defun theme-colors (display)
  "The chrome's colours, as a plist, from DISPLAY's background and
foreground and the theme's syntax colours, the way Zed's theme derives its
surfaces, borders, ghost buttons and status colours."
  (let ((background (display:display-background-color display))
        (foreground (display:display-foreground-color display)))
    (flet ((tint (amount) (mix background foreground amount))
           (status (attribute fallback)
             (mix background (attribute-color attribute (lem:parse-color fallback)) 0.85)))
      (list :editor background
            :surface (tint 0.04)
            :panel (tint 0.03)
            :border (tint 0.15)
            :hover (tint 0.10)
            :active (tint 0.16)
            :selected (tint 0.13)
            :text foreground
            :muted (tint 0.62)
            :faint (tint 0.42)
            :accent (status 'lem:syntax-keyword-attribute "#74ade8")
            :added (status 'lem:syntax-string-attribute "#a1c181")
            :modified (status 'lem:syntax-type-attribute "#dec184")
            :deleted (status 'lem:syntax-warning-attribute "#d07277")))))

(defun color (colors name)
  "The colour NAME of COLORS, a plist from theme-colors."
  (getf colors name))

(defun ghost-button (surface id colors children &key on-click (padding 0) width height
                                                     selected (radius 6))
  "A button that shows no frame until the pointer is over it, after Zed's:
a fill under the pointer, a stronger one while pressed, and the selected
one while SELECTED.  ID names it on SURFACE, a ui-surface."
  (ui:element :id id :width (or width :fit) :height (or height :fit)
              :padding padding :radius radius :align-x :center :align-y :center
              :gap (if (numberp padding) padding (second padding))
              :background (cond ((ui-surface:pressed-p surface id) (color colors :active))
                                ((ui-surface:hovered-p surface id) (color colors :hover))
                                (selected (color colors :selected)))
              :on-click on-click
              :children children))

(defun icon-text (code color)
  "Font Awesome's icon CODE, as a text element in COLOR."
  (ui:text-element (string (code-char code)) :font :icon :color color))

(defun icon-button (surface id colors icon size scale &key on-click selected)
  "A square ghost button SIZE points across with the Font Awesome ICON,
muted until the pointer is over it, and in the accent colour while
SELECTED."
  (ghost-button surface id colors
                (list (icon-text icon (color colors (cond (selected :accent)
                                                          ((ui-surface:hovered-p surface id) :text)
                                                          (t :muted)))))
                :width (* size scale) :height (* size scale)
                :on-click on-click :selected selected))

(defun divider (colors scale &key (length 14) (direction :vertical))
  "A short rule between groups of buttons, LENGTH points long."
  (if (eq direction :vertical)
      (ui:element :padding (list 0 (* 5 scale))
                  :children (list (ui:element :width scale :height (* length scale)
                                              :background (color colors :border))))
      (ui:element :padding (list (* 5 scale) 0)
                  :children (list (ui:element :width (* length scale) :height scale
                                              :background (color colors :border))))))

(defun hairline (colors scale &key (direction :horizontal))
  "A one-point rule across the whole of its parent, as between chrome and
the editor."
  (if (eq direction :horizontal)
      (ui:element :width :grow :height scale :background (color colors :border))
      (ui:element :width scale :height :grow :background (color colors :border))))
