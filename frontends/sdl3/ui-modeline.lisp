(defpackage :lem-sdl3/ui-modeline
  (:use :cl)
  (:local-nicknames (:display :lem-sdl3/display)
                    (:statusbar :lem-sdl3/ui-statusbar)
                    (:theme :lem-sdl3/ui-theme)
                    (:ui :lem-sdl3/ui-layout)
                    (:ui-render :lem-sdl3/ui-render)
                    (:view :lem-sdl3/view))
  (:export :*chrome-modeline*
           :modeline-items
           :status-modeline-items
           :merged-p
           :build-modeline
           :sdl3-toggle-chrome-modeline)
  (:documentation "Each window's modeline drawn as UI chrome, in the look of
the rest of the SDL3 frontend's: a flat bar under a hairline, its elements
in the proportional UI font, in the colors of Lem's modeline attributes,
an element with a background of its own as a rounded badge.  It takes the modeline's row, so everything that
works on the modeline, such as dragging it to resize a window, still
does.

By default windows have no modeline, as in Zed: the current window's
modeline elements are shown in the status bar instead, without those the
rest of the chrome already shows (see *status-duplicates*).  The
:sdl3-modeline config, read at startup, chooses: :merged (the default),
:chrome or :text for a modeline in each window."))
(in-package :lem-sdl3/ui-modeline)

(defvar *chrome-modeline* t
  "True to draw each window's modeline as UI chrome; false for Lem's text
modeline.")

(defvar *text-caches* (make-hash-table :test 'eq)
  "The text cache of each view's modeline, by view.")

(defparameter *lock-icon* #xf023 "Font Awesome's lock.")

(defparameter *status-duplicates*
  '(lem:modeline-name                   ; the tab and the breadcrumbs
    lem:modeline-major-mode             ; the status bar's language
    lem:modeline-position               ; the status bar's cursor position
    lem:modeline-posline)               ; the scrollbar
  "The modeline elements left out of the status bar, as the rest of the
chrome shows them already.")

(defun default-attribute (window)
  "The attribute WINDOW's modeline is drawn in, as in Lem's: modeline for
the current window, modeline-inactive for the others."
  (lem:ensure-attribute (if (eq window (lem:current-window))
                            'lem:modeline
                            'lem:modeline-inactive)))

(defun merge-attributes (under over)
  "OVER's attribute, either a name or NIL, merged over the attribute
UNDER, or NIL."
  (let ((over (lem:ensure-attribute over nil)))
    (cond ((null over) under)
          ((null under) over)
          (t (lem:merge-attribute under over)))))

(defun text-parts (text)
  "TEXT's parts: the runs of it between two or more spaces, trimmed, without
the empty ones.  A modeline element that shows several things, as
lisp-mode's package and connection, parts them so."
  (loop :with start := 0
        :for break := (search "  " text :start2 start)
        :for part := (string-trim " " (subseq text start break))
        :unless (string= part "")
          :collect part
        :while break
        :do (setf start (or (position #\Space text :start break :test-not #'char=)
                            (length text)))))

(defun modeline-items (window &optional (default (default-attribute window)))
  "WINDOW's modeline as a list of (TEXT ELEMENT ALIGNMENT ATTRIBUTE): its
elements' text, each of its parts (see text-parts) an item, the element, :LEFT or
:RIGHT, and the attribute Lem's text modeline would draw it in: DEFAULT,
the modeline's own, under the one the format gives the element, under the
one the element asks for.  With DEFAULT NIL, ATTRIBUTE is the element's
own, or NIL if it has none."
  (loop :for item :in (lem:modeline-elements window)
        :for element := (if (consp item) (first item) item)
        :append
        (multiple-value-bind (text attribute alignment)
            (lem:convert-modeline-element element window)
          (let ((alignment (if (eq :right (or alignment (and (consp item) (third item))))
                               :right
                               :left))
                (attribute (merge-attributes
                            (merge-attributes default (and (consp item) (second item)))
                            attribute))
                (parts (text-parts (princ-to-string (or text "")))))
            (loop :for part :in (if (eq alignment :right) (reverse parts) parts)
                  :collect (list part element alignment attribute))))))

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
attribute's colors: a rounded badge when it has a background and that is
not BAR's."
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
        (if (and label background (not (lem:color-equal background bar)))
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

(defun merged-p ()
  "True if windows have no modeline of their own, their elements in the
status bar instead."
  (not (lem:frame-enable-window-modeline-per-window (lem:current-frame))))

(defun status-items (items read-only)
  "The modeline ITEMS (see modeline-items) the status bar shows: without
*status-duplicates*, and with modeline-write-info only when READ-ONLY, as
the tab shows whether the buffer is modified."
  (remove-if (lambda (item)
               (let ((element (second item)))
                 (or (member element *status-duplicates*)
                     (and (eq element 'lem:modeline-write-info) (not read-only)))))
             items))

(defun status-modeline-items (window)
  "WINDOW's modeline items for the status bar (see status-items), in their
elements' own attributes."
  (status-items (modeline-items window nil)
                (lem:buffer-read-only-p (lem:window-buffer window))))

(defun set-colors (attribute)
  "The foreground and background colours ATTRIBUTE sets, as it draws them
(swapped when it is reversed), NIL for one it leaves to what is under it."
  (if (null attribute)
      (values nil nil)
      (let ((foreground (lem:parse-color (lem:attribute-foreground attribute)))
            (background (lem:parse-color (lem:attribute-background attribute))))
        (if (lem:attribute-reverse attribute)
            (values background foreground)
            (values foreground background)))))

(defun status-item (item colors)
  "The modeline ITEM (see modeline-items) in the status bar's colours
(COLORS, see lem-sdl3/ui-theme:theme-colors): a colour its attribute shares
with the modeline's own is the status bar's, its text muted and its
background the bar's (:surface), and the others are kept, so that an element that
stands out on the modeline, as vi-mode's state does, stands out here."
  (destructuring-bind (text element alignment attribute) item
    (multiple-value-bind (modeline-foreground modeline-background)
        (attribute-colors (lem:ensure-attribute 'lem:modeline))
      (multiple-value-bind (foreground background) (set-colors attribute)
        (flet ((own (color modeline)
                 (and color (not (and modeline (lem:color-equal color modeline))) color)))
          (list text element alignment
                (lem:make-attribute
                 :foreground (or (own foreground modeline-foreground)
                                 (theme:color colors :muted))
                 :background (or (own background modeline-background)
                                 (theme:color colors :surface)))))))))

(defun modeline-status (alignment colors scale)
  "The status bar elements of the status window's modeline items aligned
ALIGNMENT, in the order Lem's modeline lays them out, or NIL unless
modelines are merged into the status bar."
  (when (merged-p)
    (let* ((window (statusbar:status-window))
           (elements (loop :for item :in (status-modeline-items window)
                           :when (eq alignment (third item))
                             :collect (item-element window (status-item item colors)
                                                    (theme:color colors :surface) scale))))
      (when elements
        ;; One row, its items as far apart as the status bar's own (their
        ;; padding, 6 points a side, and its gap of 2), and as far from them.
        (list (ui:element :align-y :center :gap (* 14 scale)
                          :padding (list 0 (* 6 scale))
                          :children (if (eq alignment :right)
                                        (reverse elements)
                                        elements)))))))

(defun modeline-left (surface colors scale)
  "The status bar's left modeline items."
  (declare (ignore surface))
  (modeline-status :left colors scale))

(defun modeline-right (surface colors scale)
  "The status bar's right modeline items."
  (declare (ignore surface))
  (modeline-status :right colors scale))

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

;; The modeline's left items after the dock's buttons at the left, its right
;; ones before the status bar's own at the right.
(unless (find 'modeline-left statusbar:*statusbar-items* :key #'second)
  (setf statusbar:*statusbar-items*
        (append (remove :right statusbar:*statusbar-items* :key #'first)
                (list '(:left modeline-left) '(:right modeline-right))
                (remove :left statusbar:*statusbar-items* :key #'first))))
