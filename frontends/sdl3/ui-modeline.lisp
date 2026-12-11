(defpackage :lem-sdl3/ui-modeline
  (:use :cl)
  (:local-nicknames (:display :lem-sdl3/display)
                    (:theme :lem-sdl3/ui-theme)
                    (:ui :lem-sdl3/ui-layout)
                    (:ui-render :lem-sdl3/ui-render)
                    (:view :lem-sdl3/view))
  (:export :*chrome-modeline*
           :modeline-items
           :build-modeline
           :sdl3-toggle-chrome-modeline)
  (:documentation "Each window's modeline drawn as UI chrome, in the look of
the rest of the SDL3 frontend's: a flat bar under a hairline, its elements
in the proportional UI font, in the colors of Lem's modeline attributes,
an element with a background of its own as a rounded badge.  It takes the modeline's row, so everything that
works on the modeline, such as dragging it to resize a window, still
does."))
(in-package :lem-sdl3/ui-modeline)

(defvar *chrome-modeline* t
  "True to draw each window's modeline as UI chrome; false for Lem's text
modeline.")

(defvar *text-caches* (make-hash-table :test 'eq)
  "The text cache of each view's modeline, by view.")

(defparameter *lock-icon* #xf023 "Font Awesome's lock.")

(defun default-attribute (window)
  "The attribute WINDOW's modeline is drawn in, as in Lem's: modeline for
the current window, modeline-inactive for the others."
  (lem:ensure-attribute (if (eq window (lem:current-window))
                            'lem:modeline
                            'lem:modeline-inactive)))

(defun merge-attributes (under over)
  "OVER's attribute merged over UNDER's, either a name or NIL."
  (let ((over (lem:ensure-attribute over nil)))
    (if over (lem:merge-attribute under over) under)))

(defun modeline-items (window)
  "WINDOW's modeline as a list of (TEXT ELEMENT ALIGNMENT ATTRIBUTE): its
elements' text, trimmed and without the empty ones, the element, :LEFT or
:RIGHT, and the attribute Lem's text modeline would draw it in: the
modeline's own, under the one the format gives the element, under the one
the element asks for."
  (let ((default (default-attribute window)))
    (loop :for item :in (lem:modeline-elements window)
          :for element := (if (consp item) (first item) item)
          :append
          (multiple-value-bind (text attribute alignment)
              (lem:convert-modeline-element element window)
            (let ((text (string-trim " " (princ-to-string (or text ""))))
                  (alignment (or alignment (and (consp item) (third item)) :left)))
              (unless (string= text "")
                (list (list text element
                            (if (eq alignment :right) :right :left)
                            (merge-attributes
                             (merge-attributes default (and (consp item) (second item)))
                             attribute)))))))))

(defun attribute-colors (attribute)
  "The foreground and background colors ATTRIBUTE draws in, swapped when it
is reversed."
  (let ((foreground (lem:attribute-foreground-color attribute))
        (background (lem:attribute-background-color attribute)))
    (if (lem:attribute-reverse attribute)
        (values background foreground)
        (values foreground background))))

(defun item-element (window item bar scale)
  "The element of the modeline ITEM (see modeline-items) of WINDOW, in its
attribute's colors: a rounded badge when its background is not BAR's."
  (destructuring-bind (text element alignment attribute) item
    (declare (ignore alignment))
    (multiple-value-bind (foreground background) (attribute-colors attribute)
      (let ((label
              (if (eq element 'lem:modeline-write-info)
                  (let ((buffer (lem:window-buffer window)))
                    (cond ((lem:buffer-read-only-p buffer)
                           (theme:icon-text *lock-icon* foreground))
                          ((lem:buffer-modified-p buffer)
                           (ui:text-element "●" :color foreground))))
                  (ui:text-element text :color foreground))))
        (if (and label (not (lem:color-equal background bar)))
            (ui:element :background background :radius (* 4 scale)
                        :padding (list (* 1 scale) (* 6 scale))
                        :children (list label))
            label)))))

(defun build-modeline (window width height scale colors)
  "The elements of WINDOW's modeline, WIDTH by HEIGHT pixels: a hairline
over a row of its items, the left ones, then room, then the right ones,
the first of them at the right edge as in Lem's text modeline.  The bar
and its items keep the colors of Lem's modeline attributes."
  (let ((bar (nth-value 1 (attribute-colors (default-attribute window))))
        (items (modeline-items window)))
    (flet ((side (alignment)
             (loop :for item :in items
                   :when (eq alignment (third item))
                     :collect (item-element window item bar scale))))
      (ui:element
       :direction :column :width width :height height :clip t
       :background bar
       :children
       (list (theme:hairline colors scale)
             (ui:element :width :grow :height :grow :align-y :center
                         :padding (list 0 (* 10 scale)) :gap (* 8 scale)
                         :children (append (side :left)
                                           (list (ui:element :width :grow))
                                           ;; Lem lays the right ones out from the
                                           ;; right edge in, the first outermost.
                                           (reverse (side :right)))))))))

(defun view-text-cache (view)
  (or (gethash view *text-caches*)
      (setf (gethash view *text-caches*) (ui-render:make-text-cache))))

(defun render-modeline (view display height)
  "Draw VIEW's modeline as chrome on its texture, in its last row, HEIGHT
pixels high."
  (let* ((width (view:view-texture-size view display))
         (y (- (lem-if:view-height (lem-core:implementation) view) height))
         (scale (round (first (display:display-scale display))))
         (root (build-modeline (view:view-window view) width height scale
                               (theme:theme-colors display))))
    (ui-render:render-commands (view-text-cache view) display
                               (ui:layout root 0 y width height
                                          (ui-render:display-measure-function display)))))

(defmethod lem-if:render-line-on-modeline :around ((implementation lem-sdl3/sdl3:sdl3)
                                                   view left-objects right-objects
                                                   default-attribute height)
  (declare (ignore left-objects right-objects default-attribute))
  (if *chrome-modeline*
      (display:with-display (display)
        (render-modeline view display height))
      (call-next-method)))

(defmethod lem-if:delete-view :after ((implementation lem-sdl3/sdl3:sdl3) view)
  (alexandria:when-let ((cache (gethash view *text-caches*)))
    (remhash view *text-caches*)
    (display:with-display (display)
      (display:with-renderer (display)
        (ui-render:release-text-cache cache)))))

(lem:define-command sdl3-toggle-chrome-modeline () ()
  "Switch each window's modeline between UI chrome and Lem's text."
  (setf *chrome-modeline* (not *chrome-modeline*))
  (lem:redraw-display :force t))

(lem:add-hook lem:*after-init-hook*
              (lambda ()
                (when (eq :text (lem:config :sdl3-modeline))
                  (setf *chrome-modeline* nil))))
