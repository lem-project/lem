(defpackage :lem-sdl3/ui-dock
  (:use :cl)
  (:local-nicknames (:chrome :lem-sdl3/chrome)
                    (:display :lem-sdl3/display)
                    (:statusbar :lem-sdl3/ui-statusbar)
                    (:theme :lem-sdl3/ui-theme)
                    (:tooltip :lem-sdl3/ui-tooltip)
                    (:ui :lem-sdl3/ui-layout)
                    (:ui-surface :lem-sdl3/ui-surface))
  (:export :panel
           :panel-name
           :panel-title
           :panel-icon
           :panel-side
           :panel-scroll
           :panel-command
           :build-panel
           :register-panel
           :find-panel
           :open-panel
           :toggle-panel
           :panel-open-p
           :list-rows
           :scroll-into-view
           :row-height)
  (:documentation "Docks for the SDL3 window, after Zed's: panels along the
left, right and bottom of the editor, one shown at a time on each side,
opened and closed from buttons in the status bar, with a header naming the
panel and an edge to drag to resize it.  A panel either draws its own
elements (see build-panel) or, like Zed's terminal and agent panels, runs a
Lem command that shows a buffer of its own."))
(in-package :lem-sdl3/ui-dock)

(defvar *panels* '()
  "The registered panels, in the order their buttons go in the status
bar.")

(defvar *docks* '()
  "The dock on each side that has been opened, as a plist by side.")

(defparameter *dock-sizes* '(:left 260 :right 320 :bottom 240)
  "The size each side's dock opens at, in window coordinates.")

(defparameter *header-height* 30
  "A panel header's height, in window coordinates.")

(defparameter *close-icon* #xf00d "Font Awesome's times.")

(defclass panel ()
  ((name :initarg :name
         :reader panel-name
         :documentation "A keyword naming the panel.")
   (title :initarg :title
          :reader panel-title)
   (icon :initarg :icon
         :reader panel-icon
         :documentation "The Font Awesome code point of its status bar button.")
   (side :initarg :side
         :initform :left
         :reader panel-side
         :type (member :left :right :bottom))
   (scroll :initform 0
           :accessor panel-scroll
           :documentation "The first row shown, for panels that list rows.")
   (command :initarg :command
            :initform nil
            :reader panel-command
            :documentation "The name of a Lem command its button runs in
place of opening the panel, or NIL."))
  (:documentation "A panel a dock shows."))

(defgeneric build-panel (panel surface width height scale colors)
  (:documentation "The elements of PANEL's contents, under its header, WIDTH
by HEIGHT pixels, on SURFACE (a ui-surface, for hovered-p).  Called on the
main thread while the editor waits, every frame."))

(defclass dock (tooltip:tooltip-surface)
  ((panel :initarg :panel
          :accessor dock-panel
          :documentation "The panel shown."))
  (:documentation "A dock's surface, along one side, showing one panel."))

;;; Panels

(defun register-panel (panel)
  "Add PANEL, a panel, to the docks, with a button in the status bar,
replacing the one of its name."
  (setf *panels* (append (remove (panel-name panel) *panels* :key #'panel-name)
                         (list panel)))
  panel)

(defun find-panel (name)
  "The registered panel named NAME, a keyword, or NIL."
  (find name *panels* :key #'panel-name))

(defun side-dock (side)
  (getf *docks* side))

(defun panel-open-p (panel)
  "True if PANEL is shown in its dock."
  (let ((dock (side-dock (panel-side panel))))
    (and dock (eq panel (dock-panel dock)) (chrome:surface-registered-p dock))))

(defun close-dock (side)
  (alexandria:when-let ((dock (side-dock side)))
    (tooltip:forget-surface dock)
    (when (chrome:surface-registered-p dock)
      (chrome:unregister-surface dock))))

(defun open-panel (panel)
  "Show PANEL in its side's dock, opening the dock."
  (let ((dock (or (side-dock (panel-side panel))
                  (setf (getf *docks* (panel-side panel))
                        (make-instance 'dock :side (panel-side panel)
                                             :inner (eq (panel-side panel) :bottom)
                                             :size (getf *dock-sizes* (panel-side panel))
                                             :panel panel
                                             :build #'build-dock)))))
    (setf (dock-panel dock) panel)
    (unless (chrome:surface-registered-p dock)
      (chrome:register-surface dock))))

(defun toggle-panel (panel)
  "Show PANEL, or hide it if it is shown; or run its command, for one that
shows a buffer of its own."
  (cond ((panel-command panel)
         (alexandria:when-let ((command (lem:find-command (panel-command panel))))
           (lem:call-command command nil)))
        ((panel-open-p panel) (close-dock (panel-side panel)))
        (t (open-panel panel)))
  (lem:send-event #'lem:redraw-display))

;;; Lists of rows

(defun row-height (scale)
  "The height of a panel's row, in pixels."
  (max (* 24 scale)
       (+ (display:display-char-height (display:current-display)) (* 6 scale))))

(defun list-rows (surface panel rows width height scale colors)
  "The elements of PANEL's list of ROWS, scrolled to its panel-scroll, in
WIDTH by HEIGHT pixels.  Each row is a plist: :ID, :DEPTH (indentation),
:CHILDREN (elements before the text, such as icons), :TEXT, :COLOR,
:SELECTED and :ON-CLICK."
  (let* ((row-height (row-height scale))
         (capacity (max 1 (floor height row-height)))
         (scroll (max 0 (min (panel-scroll panel) (- (length rows) capacity)))))
    (setf (panel-scroll panel) scroll)
    (ui:element
     :direction :column :width :grow :height :grow :clip t
     :padding (list (* 4 scale) (* 4 scale))
     :children
     (loop :for row :in (nthcdr scroll rows)
           :repeat capacity
           :collect (let ((id (getf row :id)))
                      (ui:element
                       :id id :width (- width (* 8 scale)) :height row-height
                       :align-y :center :gap (* 6 scale) :radius (* 4 scale)
                       :padding (list 0 (* 6 scale) 0
                                      (+ (* 6 scale) (* (getf row :depth 0) 14 scale)))
                       :background (cond ((ui-surface:pressed-p surface id)
                                          (theme:color colors :active))
                                         ((ui-surface:hovered-p surface id)
                                          (theme:color colors :hover))
                                         ((getf row :selected) (theme:color colors :selected)))
                       ;; Zed outlines the selected row in the accent color.
                       :border-color (and (getf row :selected) (theme:color colors :accent))
                       :border-width (if (getf row :selected) scale 0)
                       :on-click (getf row :on-click)
                       :children (append (getf row :children)
                                         (list (ui:text-element
                                                (getf row :text)
                                                :color (or (getf row :color)
                                                           (theme:color colors :text)))))))))))

(defun scroll-showing (index scroll capacity)
  "The first row to show so that row INDEX is among the CAPACITY rows
shown: SCROLL when it is already, otherwise the one that puts it in the
middle."
  (if (and (<= scroll index) (< index (+ scroll capacity)))
      scroll
      (max 0 (- index (floor capacity 2)))))

(defun scroll-into-view (panel index height scale)
  "Scroll PANEL's list, HEIGHT pixels high (as list-rows is given), so
that its row INDEX is shown."
  (setf (panel-scroll panel)
        (scroll-showing index (panel-scroll panel)
                        (max 1 (floor height (row-height scale))))))

;;; The dock

(defun dock-scale ()
  (round (first (display:display-scale (display:current-display)))))

(defun build-dock (dock width height scale)
  "The dock's elements: its panel's header and contents, with the edge
toward the editor a rule that can be dragged."
  (let* ((colors (theme:theme-colors (display:current-display)))
         (panel (dock-panel dock))
         (side (chrome:surface-side dock))
         (header-height (* *header-height* scale))
         (handle (ui:element :id :resize
                             :width (if (eq side :bottom) :grow (* 4 scale))
                             :height (if (eq side :bottom) (* 4 scale) :grow)
                             :background (if (or (ui-surface:hovered-p dock :resize)
                                                 (ui-surface:pressed-p dock :resize))
                                             (theme:color colors :accent)
                                             (theme:color colors :border))))
         (content-width (if (eq side :bottom) width (- width (* 4 scale))))
         (body (ui:element
                :direction :column :clip t
                :width (if (eq side :bottom) :grow content-width) :height :grow
                :children
                (list (ui:element
                       :width :grow :height header-height :align-y :center
                       :padding (list 0 (* 6 scale) 0 (* 12 scale))
                       :children
                       (list (ui:text-element (panel-title panel) :color (theme:color colors :muted))
                             (ui:element :width :grow)
                             (theme:icon-button dock :close colors *close-icon* 20 scale
                                                :on-click (lambda ()
                                                            (close-dock side)
                                                            (lem:redraw-display)))))
                      (build-panel panel dock content-width
                                   (- height header-height (if (eq side :bottom) (* 4 scale) 0))
                                   scale colors)))))
    (ui:element :direction (if (eq side :bottom) :column :row)
                :width :grow :height :grow :background (theme:color colors :panel)
                :children (ecase side
                            (:left (list body handle))
                            (:right (list handle body))
                            (:bottom (list handle body))))))

(defmethod tooltip:element-tooltip ((dock dock) id)
  (case id
    (:close (values (format nil "Close ~A" (panel-title (dock-panel dock)))))
    (:resize (values "Drag to Resize"))))

(defmethod chrome:surface-mouse-event :after ((dock dock) kind x y button)
  (case kind
    (:motion
     (when (equal :resize (ui-surface:ui-surface-pressed dock))
       (let* ((scale (dock-scale))
              (size (chrome:surface-size dock))
              (new (ecase (chrome:surface-side dock)
                     (:left (round x scale))
                     (:right (- size (round x scale)))
                     (:bottom (- size (round y scale))))))
         (chrome:resize-surface dock (max 120 (min 900 new))))))
    (:wheel
     (when (numberp button)
       (let ((panel (dock-panel dock)))
         (setf (panel-scroll panel) (max 0 (- (panel-scroll panel) (* 3 button))))
         (lem:redraw-display))))))

;;; The status bar's buttons

(defun panel-buttons (side surface colors scale)
  "The status bar's buttons for the panels in SIDE-docks, which are :LEFT,
or :RIGHT for the right and bottom ones, as Zed places them."
  (loop :for panel :in *panels*
        :when (if (eq side :left)
                  (eq (panel-side panel) :left)
                  (member (panel-side panel) '(:right :bottom)))
          :collect (statusbar:status-item surface (list :panel (panel-name panel)) colors scale nil
                                          :icon (panel-icon panel)
                                          :selected (panel-open-p panel)
                                          :tooltip (panel-title panel)
                                          :on-click (let ((panel panel))
                                                      (lambda () (toggle-panel panel))))))

(defun left-panel-buttons (surface colors scale)
  (ui:element :gap (* 2 scale) :align-y :center
              :children (panel-buttons :left surface colors scale)))

(defun right-panel-buttons (surface colors scale)
  (ui:element :gap (* 2 scale) :align-y :center
              :children (panel-buttons :right surface colors scale)))

(unless (assoc :left statusbar:*statusbar-items*)
  (push '(:left left-panel-buttons) statusbar:*statusbar-items*))
(unless (find 'right-panel-buttons statusbar:*statusbar-items* :key #'second)
  (setf statusbar:*statusbar-items*
        (append statusbar:*statusbar-items* (list '(:right right-panel-buttons)))))

(lem:define-command sdl3-toggle-panel (name) ((:string "Panel: "))
  "Show or hide the SDL3 frontend's dock panel NAME, such as project."
  (alexandria:if-let ((panel (find-panel (intern (string-upcase name) :keyword))))
    (toggle-panel panel)
    (lem:editor-error "No panel named ~A" name)))
