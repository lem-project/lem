(defpackage :lem-sdl3/ui-panes
  (:use :cl)
  (:local-nicknames (:chrome :lem-sdl3/chrome)
                    (:display :lem-sdl3/display)
                    (:sdl3 :lem-sdl3/sdl3)
                    (:tabbar :lem-sdl3/ui-tabbar)
                    (:theme :lem-sdl3/ui-theme)
                    (:toolbar :lem-sdl3/ui-toolbar)
                    (:tooltip :lem-sdl3/ui-tooltip)
                    (:ui :lem-sdl3/ui-layout)
                    (:ui-surface :lem-sdl3/ui-surface)
                    (:view :lem-sdl3/view))
  (:export :header-heights
           :header-rows
           :show-pane-headers
           :hide-pane-headers)
  (:documentation "A header over each pane, as Zed has: the pane's tabs
(see lem-sdl3/ui-tabbar) and under them its toolbar (see
lem-sdl3/ui-toolbar), each pane's own however the frame is split.  The core
keeps rows at the top of each window of the window tree for it (see
lem-if:window-header-rows): as many as the header's height takes, the
toolbar row taking the part of the last one it does not need.  The headers
are an overlay over the editor's cells, drawn in those rows."))
(in-package :lem-sdl3/ui-panes)

(defparameter *tab-row-height* 34
  "The tab row's height in window coordinates (points on macOS).")

(defparameter *toolbar-row-height* 32
  "The toolbar row's least height in window coordinates.")

(defparameter *panes-order* 52
  "The headers' place among the overlays: over the scrollbars (50), under
the floating windows' layer (60).")

(defvar *surface* nil
  "The headers' overlay while it is shown, or NIL.")

(defvar *rows* nil
  "The header rows the views were last placed for (see
lem-core:window-header-rows-changed), or NIL before the first frame.")

(defvar *header-rects* '()
  "Each header drawn in the last frame, as (WINDOW X Y WIDTH HEIGHT) in
pixels, which the mouse is tested against on the main thread.")

(defclass panes-surface (tooltip:tooltip-surface) ()
  (:default-initargs :side :overlay :order *panes-order*)
  (:documentation "Draws the panes' headers."))

(defun header-heights (tabs toolbar scale char-height)
  "The header's rows, and the tab row's and toolbar row's heights in
pixels, as values, for rows CHAR-HEIGHT pixels high at SCALE, with the TABS
and the TOOLBAR shown or not: no rows if neither is."
  (let* ((tab-height (if tabs (* *tab-row-height* scale) 0))
         (least (+ tab-height (if toolbar (* *toolbar-row-height* scale) 0))))
    (if (plusp least)
        (let ((rows (ceiling least char-height)))
          (values rows
                  (if toolbar tab-height (* rows char-height))
                  (if toolbar (- (* rows char-height) tab-height) 0)))
        (values 0 0 0))))

(defun header-rows ()
  "The header rows of the current display, with the rows shown, and the
tab and toolbar rows' heights in pixels, as values (see header-heights)."
  (let ((display (display:current-display)))
    (if (and *surface* display)
        (header-heights tabbar:*show-tabs* toolbar:*show-toolbar*
                        (round (first (display:display-scale display)))
                        (display:display-char-height display))
        (values 0 0 0))))

(defmethod lem-if:window-header-rows ((implementation sdl3:sdl3))
  (values (header-rows)))

(defun note-rows (rows)
  "Place the views again if the header rows changed since they were last
placed, as after a font or the rows shown changed."
  (unless (eql rows *rows*)
    (setf *rows* rows)
    (lem:send-event #'lem:window-header-rows-changed)))

(defun header-element (surface window display colors scale tab-height toolbar-height)
  "WINDOW's header, floating over the rows above its view, and its rectangle
as a list (WINDOW X Y WIDTH HEIGHT)."
  (multiple-value-bind (x y width) (view:view-pixel-rect (lem:window-view window) display)
    (let* ((height (+ tab-height toolbar-height))
           (top (- y height))
           (measure (let ((measure (lem-sdl3/ui-render:display-measure-function display)))
                      (lambda (string) (values (funcall measure string :ui))))))
      (values
       (ui:element
        :floating (list :attach :top-left :offset-x x :offset-y top)
        :width width :height height :direction :column :clip t
        :children (list (when (plusp tab-height)
                          (tabbar:tab-row surface window colors scale width tab-height measure))
                        (when (plusp toolbar-height)
                          (toolbar:breadcrumb-row surface window colors scale toolbar-height))))
       (list window x top width height)))))

(defun build-panes (surface width height scale)
  (declare (ignore width height))
  (multiple-value-bind (rows tab-height toolbar-height) (header-rows)
    (note-rows rows)
    (let ((display (display:current-display))
          (rects '())
          (children '()))
      (when (and display (plusp rows))
        (let ((colors (theme:theme-colors display)))
          (dolist (window (lem:window-list))
            (when (plusp (lem:window-header-rows window))
              (multiple-value-bind (element rect)
                  (header-element surface window display colors scale tab-height toolbar-height)
                (push element children)
                (push rect rects))))))
      (setf *header-rects* rects)
      (ui:element :width :grow :height :grow :children (nreverse children)))))

(defun window-at (x y)
  "The window whose header is under X, Y pixels, or NIL."
  (first (find-if (lambda (rect)
                    (destructuring-bind (rx ry rw rh) (rest rect)
                      (and (<= rx x) (< x (+ rx rw)) (<= ry y) (< y (+ ry rh)))))
                  *header-rects*)))

(defmethod chrome:surface-hit-p ((surface panes-surface) x y)
  (and (window-at x y) t))

(defmethod tooltip:element-tooltip ((surface panes-surface) id)
  (multiple-value-bind (text keys) (tabbar:tab-tooltip id)
    (if text
        (values text keys)
        (toolbar:toolbar-tooltip id))))

(defmethod chrome:surface-mouse-event :after ((surface panes-surface) kind x y button)
  ;; The wheel over a pane's tabs scrolls them.
  (when (and (eq kind :wheel) (numberp button) (not (zerop button)) tabbar:*show-tabs*)
    (alexandria:when-let ((window (window-at x y)))
      (lem:send-event (lambda ()
                        (unless (lem:deleted-window-p window)
                          (tabbar:scroll-tabs window (if (plusp button) -1 1))
                          (lem:redraw-display)))))))

(defun show-pane-headers ()
  "Show a header over each pane."
  (unless *surface*
    (setf *surface* (make-instance 'panes-surface :build #'build-panes))
    (chrome:register-surface *surface*)
    (lem:send-event #'lem:redraw-display)))

(defun hide-pane-headers ()
  "Hide the panes' headers, giving their rows back to the text."
  (alexandria:when-let ((surface *surface*))
    (tooltip:forget-surface surface)
    (setf *surface* nil
          *header-rects* '())
    (chrome:unregister-surface surface)
    (note-rows 0)))

(lem:add-hook lem:*after-init-hook*
              (lambda ()
                (when (display:current-display)
                  (show-pane-headers))))
