(defpackage :lem-sdl3/ui-popups
  (:use :cl)
  (:local-nicknames (:chrome :lem-sdl3/chrome)
                    (:display :lem-sdl3/display)
                    (:theme :lem-sdl3/ui-theme)
                    (:ui-render :lem-sdl3/ui-render)
                    (:view :lem-sdl3/view))
  (:export :*chrome-popups*
           :panel-rect
           :inside-any-p
           :popup-background
           :sdl3-toggle-chrome-popups)
  (:documentation "Lem's floating windows with a border (the M-x prompt and
its completion list, completion and context menus, and messages) drawn as
the chrome's popovers, after Zed's: a rounded panel a shade lighter than the
editor, with a hairline outline and a soft shadow, rather than a box of
lines, and the menu's selected row in the chrome's colours.  A prompt's
completion list hangs from the prompt in the same panel, under a hairline,
as Zed's command palette.  Side windows keep their own look.

The chrome over the editor (the gutter, indent guides, scrollbars and
minimap) is drawn after the windows, so floating windows are drawn again
over it, by an overlay of their own that gives the mouse over them to the
editor."))
(in-package :lem-sdl3/ui-popups)

(defvar *chrome-popups* t
  "True to draw floating windows as the chrome's popovers.")

(defvar *menu-colors* nil
  "The (FOREGROUND BACKGROUND) style-menu last gave the menu's selected row,
so it changes only colours of its own, never a theme's or an init file's.")

(defvar *floating-layer* nil
  "The overlay that draws floating windows over the editor's chrome, while
it is registered.")

(defvar *floating-rects* '()
  "The rectangles, as (X Y WIDTH HEIGHT) in pixels, the floating windows
took in the last frame, for the mouse (read on the main thread).")

(defparameter *floating-layer-order* 60
  "The floating layer's order among the overlays: over the gutter (40),
indent guides (45) and scrollbars (50), under tooltips (100).")

(defparameter *panel-tint* 0.06
  "How far toward the text colour a popover's panel is from the editor's
background.")

(defparameter *radius* 6
  "A popover's corner radius in points.")

(defparameter *shadow* '(0.16 0.10 0.05)
  "The opacity of each ring of a popover's shadow, a point wide, from the
panel out.")

(defparameter *default-menu-colors* '("white" "RoyalBlue")
  "The foreground and background Lem gives popup-menu-attribute.")

(defun panel-rect (x y width height char-width char-height shape)
  "The rectangle, as values X, Y, WIDTH and HEIGHT in pixels, of the panel
of a floating window whose text is at X, Y, WIDTH by HEIGHT pixels: half a
cell around it, the room the window's border has.  A list hanging from a
prompt (SHAPE :DROP-CURTAIN) reaches up over the whole cell between them,
which the prompt's panel ends in the middle of, so the two make one."
  (let ((pad-x (ceiling char-width 2))
        (pad-y (floor char-height 2)))
    (if (eq shape :drop-curtain)
        (values (- x pad-x) (- y char-height)
                (+ width (* 2 pad-x)) (+ height char-height pad-y))
        (values (- x pad-x) (- y pad-y)
                (+ width (* 2 pad-x)) (+ height (* 2 pad-y))))))

(defun popover-p (window)
  "True if WINDOW is drawn as a popover: it is floating, has a border, and
is not a side window."
  (and *chrome-popups*
       (lem:floating-window-p window)
       (lem:window-border window)
       (< 0 (lem:window-border window))
       (member (lem:floating-window-border-shape window) '(nil :drop-curtain))))

(defun panel-color (display)
  "A popover's panel colour on DISPLAY."
  (theme:mix (display:display-background-color display)
             (display:display-foreground-color display)
             *panel-tint*))

(defun popup-background (display)
  "A popover's panel colour on DISPLAY, as the #RRGGBB string Lem takes for
a window's background."
  (lem:color-to-hex-string (panel-color display)))

(defmethod lem-if:floating-window-background-color ((implementation lem-sdl3/sdl3:sdl3) window)
  (when (popover-p window)
    (alexandria:when-let ((display (display:current-display)))
      ;; Not under the colour of the window being drawn, which is what is
      ;; being chosen.
      (let ((lem-if:*background-color-of-drawing-window* nil))
        (popup-background display)))))

(defun draw-panel (display x y width height shape)
  "Draw the popover panel of a floating window whose text is at X, Y, WIDTH
by HEIGHT pixels on DISPLAY: its shadow, the panel and its outline, and
under a prompt (SHAPE :DROP-CURTAIN), a hairline between the two."
  (let* ((scale (round (first (display:display-scale display))))
         (colors (let ((lem-if:*background-color-of-drawing-window* nil))
                   (theme:theme-colors display)))
         (panel (let ((lem-if:*background-color-of-drawing-window* nil))
                  (panel-color display)))
         (black (lem:make-color 0 0 0)))
    (multiple-value-bind (px py pw ph)
        (panel-rect x y width height
                    (display:display-char-width display) (display:display-char-height display)
                    shape)
      (let ((radius (min (* *radius* scale) (ceiling (display:display-char-width display) 2))))
        ;; The shadow, from the outermost ring in; none over the prompt above
        ;; a list hanging from it.
        (loop :for alpha :in (reverse *shadow*)
              :for ring :downfrom (length *shadow*) :above 0
              :for grow := (* ring scale)
              :do (ui-render:fill-box display (ui-render:translucent black alpha)
                                      (- px grow)
                                      (if (eq shape :drop-curtain) py (- py grow))
                                      (+ pw (* 2 grow))
                                      (+ ph grow (if (eq shape :drop-curtain) 0 grow))
                                      (+ radius grow)))
        (ui-render:fill-box display panel px py pw ph radius)
        (ui-render:stroke-box display (theme:color colors :border) px py pw ph radius scale)
        (when (eq shape :drop-curtain)
          (let ((border (theme:color colors :border)))
            ;; Square and open at the top, over the end of the prompt's
            ;; panel: its sides go on down, and a hairline divides the two.
            (ui-render:fill-box display panel px py pw radius 0)
            (ui-render:fill-box display border px py scale radius 0)
            (ui-render:fill-box display border (- (+ px pw) scale) py scale radius 0)
            (ui-render:fill-box display border
                                (+ px scale) (- y (floor (display:display-char-height display) 2))
                                (- pw (* 2 scale)) scale 0)))))))

(defmethod view:draw-window-border :around (view display (window lem:floating-window))
  (if (popover-p window)
      (progn
        (lem-sdl3/ffi:set-render-target (display:display-renderer display)
                                        (display:display-texture display))
        (multiple-value-bind (x y width height) (view:view-pixel-rect view display)
          (draw-panel display x y width height (lem:floating-window-border-shape window))))
      (call-next-method)))

(defclass floating-layer (chrome:surface) ()
  (:default-initargs :side :overlay :order *floating-layer-order*)
  (:documentation "Draws the floating windows again over the editor's
chrome, and gives the mouse over them to the editor."))

(defun inside-any-p (rects x y)
  "True if X, Y is inside one of RECTS, each (X Y WIDTH HEIGHT)."
  (loop :for (rx ry rw rh) :in rects
        :thereis (and (<= rx x) (< x (+ rx rw)) (<= ry y) (< y (+ ry rh)))))

(defun floating-rect (view display window)
  "The rectangle WINDOW's VIEW takes on DISPLAY, its panel or border
included, as (X Y WIDTH HEIGHT) in pixels."
  (multiple-value-bind (x y width height) (view:view-pixel-rect view display)
    (if (and (lem:window-border window) (< 0 (lem:window-border window)))
        (multiple-value-list
         (panel-rect x y width height
                     (display:display-char-width display) (display:display-char-height display)
                     (lem:floating-window-border-shape window)))
        (list x y width height))))

(defmethod chrome:render-surface ((layer floating-layer) display width height)
  (declare (ignore width height))
  (let ((rects '()))
    (dolist (window (lem:frame-floating-windows (lem:current-frame)))
      (let ((view (lem:window-view window)))
        (when (and (typep view 'view:view) (not (lem:side-window-p window)))
          (view:draw-window-border view display window)
          (view:render-view-texture-to-display view display)
          (push (floating-rect view display window) rects))))
    (setf *floating-rects* rects)))

(defmethod chrome:surface-hit-p ((layer floating-layer) x y)
  (and (inside-any-p *floating-rects* x y) :editor))

(defun show-floating-layer ()
  "Draw floating windows over the editor's chrome."
  (unless *floating-layer*
    (setf *floating-layer* (make-instance 'floating-layer))
    (chrome:register-surface *floating-layer*)))

(defun style-menu (display)
  "Give the menus' selected row the chrome's colours on DISPLAY, unless the
theme or an init file gave it colours of its own."
  (let* ((attribute (lem:ensure-attribute 'lem/popup-menu:popup-menu-attribute))
         (current (list (lem:attribute-foreground attribute)
                        (lem:attribute-background attribute))))
    (when (or (equal current *default-menu-colors*) (equal current *menu-colors*))
      (let* ((colors (theme:theme-colors display))
             (new (list (lem:color-to-hex-string (theme:color colors :text))
                        (lem:color-to-hex-string (theme:color colors :active)))))
        (setf *menu-colors* new)
        (lem:set-attribute 'lem/popup-menu:popup-menu-attribute
                           :foreground (first new) :background (second new))))))

(defun restyle ()
  (alexandria:when-let ((display (display:current-display)))
    (when *chrome-popups*
      (style-menu display))))

(lem:define-command sdl3-toggle-chrome-popups () ()
  "Switch floating windows between the chrome's popovers and Lem's boxes."
  (setf *chrome-popups* (not *chrome-popups*))
  (lem:redraw-display :force t))

(lem:add-hook lem:*after-load-theme-hook* 'restyle)

(lem:add-hook lem:*after-init-hook*
              (lambda ()
                (unless (lem:config :sdl3-popups t)
                  (setf *chrome-popups* nil))
                (when (display:current-display)
                  (show-floating-layer)
                  (restyle))))
