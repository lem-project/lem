(defpackage :lem-stele
  (:use :cl)
  (:local-nicknames (:screen :lem-stele/screen)
                    (:view :lem-stele/view)
                    (:cursor-blink :lem-stele/cursor-blink)
                    (:platform :clairn/platform))
  (:export :stele
           :cell-size
           :load-image))
(in-package :lem-stele)

;;; Lem drawn by Clairn through Stele (Clairn's GUI framework): the window
;;; is a Stele application whose page has a widget for each of Lem's
;;; windows and for the bar of each modeline (screen.lisp), a native
;;; element that paints it cell by cell.
;;; Lem lays the display out in cells, as for a terminal (cell-width
;;; is 1); the screen turns cells into pixels with its font.

(defparameter *css*
  "#app { overflow: hidden; }
.lem-screen { position: relative; width: 100%; height: 100%; overflow: hidden; }
.lem-background { position: absolute; left: 0; top: 0; width: 100%; height: 100%; outline: none; }
.lem-window { position: absolute; outline: none; }
.lem-card { border-radius: 7px;
            box-shadow: 0 12px 32px rgba(0, 0, 0, 0.38), 0 2px 6px rgba(0, 0, 0, 0.24); }
.lem-modeline { border-radius: 4px;
                box-shadow: 0 2px 4px rgba(0, 0, 0, 0.28); }
.lem-modeline.lem-current { box-shadow: 0 4px 10px rgba(0, 0, 0, 0.42), 0 1px 2px rgba(0, 0, 0, 0.3); }
.lem-html { border: none; background: white; pointer-events: none; }"
  "The page of the window: the screen fills it, and each of Lem's windows is
an element placed over the background.  A floating window with a border is a
card that casts a shadow on what is below it; its radius is the screen's
*corner-radius*.  The bar of a window's modeline is an element too, above
the windows, whose shadow falls on the window below it (more for the
current window); its radius is the screen's *modeline-radius*.  A window
whose buffer is an HTML buffer shows its page in an iframe over its rows;
the mouse and the keys stay the editor's.")

(defparameter *rule-share* 0.2
  "The share of the foreground in the color of the thin lines (the line
between side-by-side windows, the border of floating windows), over the
background: they follow the color theme.")

(defparameter *local-file-prefix* "\"/local/"
  "How the pages of Lem's HTML buffers name a local file (in src=\"/local/...\"),
for the server frontend, which serves them; here they are file: URLs.")

(defparameter *image-octets-limit* (* 32 1024 1024)
  "The largest image load-image reads, in octets.")

(defclass stele (lem:implementation)
  ((screen :initform nil :accessor stele-screen)
   (views :initform '() :accessor stele-views
          :documentation "The views, oldest first.  The editor thread's.")
   (foreground :initform (lem:make-color #xd8 #xd8 #xd4) :accessor stele-foreground)
   (background :initform (lem:make-color #x1e #x1f #x22) :accessor stele-background)
   (cursor-type :initform :box :accessor stele-cursor-type)
   (cursor-blink :initform (cursor-blink:make-cursor-blink) :reader stele-cursor-blink
                 :documentation "The cursor's blink (see cursor-blink.lisp).")
   (title :initform "Lem" :accessor stele-title)
   (fullscreen :initform nil :accessor stele-fullscreen))
  (:default-initargs
   :name :stele
   :redraw-after-modifying-floating-window nil
   :underline-color-support t
   :support-proportional-text t
   :html-support t)
  (:documentation "Lem's frontend that draws with Clairn, in a window of Stele."))

(defun current-screen ()
  (stele-screen (lem:implementation)))

(defun cell-size ()
  "The px of a cell of the display: its width and its height (two values)."
  (screen:cell-size (current-screen)))

;;; Images

(defun read-octets-limited (stream)
  "The octets of the binary STREAM, or NIL and why when it has more than
*IMAGE-OCTETS-LIMIT*."
  (let ((octets (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
        (chunk (make-array 65536 :element-type '(unsigned-byte 8))))
    (loop :for end := (read-sequence chunk stream)
          :while (plusp end)
          :do (when (> (+ (length octets) end) *image-octets-limit*)
                (return-from read-octets-limited
                  (values nil (format nil "larger than ~D MB"
                                      (floor *image-octets-limit* (* 1024 1024))))))
              (loop :for i :below end
                    :do (vector-push-extend (aref chunk i) octets)))
    (coerce octets '(simple-array (unsigned-byte 8) (*)))))

(defun read-image-octets (source)
  "The octets of the image SOURCE, an http(s) URL or a file, or NIL and why
when it is larger than *IMAGE-OCTETS-LIMIT*."
  (let ((stream (if (alexandria:starts-with-subseq "http" (string-downcase source))
                    (dex:get source :want-stream t :force-binary t)
                    (open source :element-type '(unsigned-byte 8)))))
    (unwind-protect (read-octets-limited stream)
      (close stream))))

(defun load-image (source continuation)
  "Load the image of SOURCE (an http(s) URL or a file) and call CONTINUATION
on the editor thread with the image (a view:image), or with NIL and why it
could not be loaded.  The octets are read in a thread of their own, and
decoded on the window's thread, whose fonts and images Clairn's are."
  (let ((screen (current-screen)))
    (flet ((answer (image &optional message)
             (lem:send-event (lambda () (funcall continuation image message)))))
      (bt2:make-thread
       (lambda ()
         (handler-case
             (multiple-value-bind (octets why) (read-image-octets source)
               (if octets
                   (screen:post-to-screen
                    screen
                    (lambda ()
                      (let ((native (ignore-errors (platform:decode-image octets))))
                        (if native
                            (answer (view:make-image native
                                                     (platform:image-width native)
                                                     (platform:image-height native)))
                            (answer nil "cannot be decoded")))))
                   (answer nil why)))
           (error (condition)
             (answer nil (princ-to-string condition)))))
       :name "lem-stele image"))))

;;; The window

(defun ask-editor-to-exit ()
  "The window's close button: Lem exits as with C-x C-c, asking first about
what is not saved; the window closes when the editor has ended.  NIL: the
window does not close now."
  (lem:send-event (lambda () (lem:exit-lem)))
  nil)

(defun end-window (screen)
  "Close the window once the editor has ended.  Any thread."
  (screen:post-to-screen screen (lambda () (stele/ui:quit-application))))

(defun restart-cursor-blink (implementation)
  "Show the cursor and blink it from the start once the editor is idle;
draw again when that shows it.  Sent to the editor before each input, so
that the cursor is shown when the editor draws after the input's command."
  (lem:send-event
   (lambda ()
     (when (cursor-blink:restart-cursor-blink (stele-cursor-blink implementation))
       (lem:redraw-display)))))

(defun resize-filter (screen previous)
  "The filter of the window's events (stele/window:*event-filter*) that
lets SCREEN fit the display to the window's new size before the page is
laid out, then gives each event to PREVIOUS (the menus')."
  (lambda (application event)
    (when (eq :resize (first event))
      (screen:resize-screen screen (second event) (third event)))
    (and previous (funcall previous application event))))

(defun run-window (implementation function)
  "Open the window and run its loop until it closes.  The main thread.
FUNCTION starts the editor thread (see lem-if:invoke); the screen calls it
when it first knows its size, which the editor asks for at once."
  (let* ((screen (screen:make-screen
                  (lambda ()
                    (funcall function
                             nil
                             (lambda (report)
                               (when report
                                 (format *error-output* "~&~A~%" report))
                               (end-window (stele-screen implementation)))))
                  :input-function (lambda () (restart-cursor-blink implementation))
                  :font-family (lem:config :stele-font-family)
                  :font-size (lem:config :stele-font-size)
                  :line-spacing (lem:config :stele-line-spacing)
                  :variable-font-family (lem:config :stele-variable-font-family)))
         (stele/ui:*confirm-quit-function* #'ask-editor-to-exit)
         (stele/window:*event-filter* (resize-filter screen stele/window:*event-filter*)))
    (setf (stele-screen implementation) screen)
    ;; the cursor blinks from the start, before any input
    (restart-cursor-blink implementation)
    (stele/window:run-application
     (lambda ()
       (stele/ui:mount (screen:screen-component screen) "#app"))
     :title (stele-title implementation)
     :width 1000
     :height 700
     :sheets (list *css*))))

(defmethod lem-if:invoke ((implementation stele) function)
  ;; Clairn's window runs on the main thread (a window of GNOME on Wayland
  ;; gets its title bar only there); the editor has a thread of its own.
  (trivial-main-thread:with-body-in-main-thread ()
    (run-window implementation function)))

;;; The display

(defmethod lem-if:get-background-color ((implementation stele))
  (stele-background implementation))

(defmethod lem-if:get-foreground-color ((implementation stele))
  (stele-foreground implementation))

(defmethod lem-if:update-foreground ((implementation stele) color-name)
  (let ((color (lem:parse-color color-name)))
    (when color
      (setf (stele-foreground implementation) color))))

(defmethod lem-if:update-background ((implementation stele) color-name)
  (let ((color (lem:parse-color color-name)))
    (when color
      (setf (stele-background implementation) color))))

(defmethod lem-if:update-cursor-shape ((implementation stele) cursor-type)
  (setf (stele-cursor-type implementation) cursor-type))

(defmethod lem-if:cursor-blink-off-p ((implementation stele))
  (cursor-blink:cursor-blink-off-p (stele-cursor-blink implementation)))

(defmethod lem-if:display-width ((implementation stele))
  (screen:screen-columns (stele-screen implementation)))

(defmethod lem-if:display-height ((implementation stele))
  (screen:screen-rows (stele-screen implementation)))

(defmethod lem-if:display-title ((implementation stele))
  (stele-title implementation))

(defmethod lem-if:set-display-title ((implementation stele) title)
  (setf (stele-title implementation) title)
  (screen:post-to-screen (stele-screen implementation)
                         (lambda () (platform:set-window-title title)))
  title)

(defmethod lem-if:display-fullscreen-p ((implementation stele))
  (stele-fullscreen implementation))

(defmethod lem-if:set-display-fullscreen-p ((implementation stele) fullscreen-p)
  (setf (stele-fullscreen implementation) fullscreen-p)
  (screen:post-to-screen (stele-screen implementation)
                         (lambda () (platform:set-window-fullscreen fullscreen-p))))

;;; Views

(defmethod lem-if:make-view ((implementation stele) window x y width height use-modeline)
  (let ((view (view:create-view window x y width height use-modeline)))
    (setf (stele-views implementation)
          (append (stele-views implementation) (list view)))
    view))

(defmethod lem-if:delete-view ((implementation stele) view)
  (setf (stele-views implementation)
        (remove view (stele-views implementation))))

(defmethod lem-if:clear ((implementation stele) view)
  (view:clear-view view))

(defmethod lem-if:set-view-size ((implementation stele) view width height)
  (view:resize-view view width height))

(defmethod lem-if:set-view-pos ((implementation stele) view x y)
  (view:move-view view x y))

(defmethod lem-if:view-width ((implementation stele) view)
  (view:view-width view))

(defmethod lem-if:view-height ((implementation stele) view)
  (view:view-height view))

(defmethod lem-if:redraw-view-before ((implementation stele) view)
  (declare (ignore view)))

(defmethod lem-if:redraw-view-after ((implementation stele) view)
  (declare (ignore view)))

(defmethod lem-if:will-update-display ((implementation stele)))

;;; Drawing

(defmethod lem-if:render-row ((implementation stele) view row)
  (view:render-line view 0 (lem-core/display:row-top row)
                    (lem-core/display:row-objects row) (lem-core/display:row-height row)))

(defmethod lem-if:render-modeline-row ((implementation stele) view row default-attribute)
  (view:render-modeline view (lem-core/display:row-objects row)
                         (lem-core/display:row-right-objects row) default-attribute))

(defmethod lem-if:clear-to-end-of-window ((implementation stele) view y)
  (view:clear-to-end-of-view view y))

(defmethod lem-if:object-width ((implementation stele) drawing-object)
  (view:object-width drawing-object))

(defmethod lem-if:object-height ((implementation stele) drawing-object)
  (view:object-height drawing-object))

(defmethod lem-if:cell-width ((implementation stele))
  1)

(defmethod lem-if:cell-height ((implementation stele))
  1)

(defmethod lem-if:char-pixel-width ((implementation stele) character)
  ;; in cells, as the views are: a fraction for proportional text
  (screen:char-advance (stele-screen implementation) character))

(defun view-html (view)
  "The page that VIEW's window shows, when its buffer is an HTML buffer, or NIL."
  (let ((buffer (lem:window-buffer (view:view-window view))))
    (when (typep buffer 'lem:html-buffer)
      (let ((html (lem:html-buffer-html buffer)))
        (with-output-to-string (out)
          (loop :with start := 0
                :for found := (search *local-file-prefix* html :start2 start)
                :do (write-string html out :start start :end (or found (length html)))
                    (unless found (return))
                    (write-string "\"file:///" out)
                    (setf start (+ found (length *local-file-prefix*)))))))))

(defun snapshot-view (view)
  (screen:make-snapshot :html (view-html view)
                        :id view
                        :kind (view:view-kind view)
                        :x (view:view-x view)
                        :y (view:view-y view)
                        :width (view:view-width view)
                        :height (view:view-height view)
                        :use-modeline (view:view-use-modeline view)
                        :border (view:view-border view)
                        :border-shape (view:view-border-shape view)
                        :lines (copy-seq (view:view-lines view))
                        :heights (copy-seq (view:view-heights view))
                        :modeline (view:view-modeline view)))

(defun cursor-position ()
  "The cell of the cursor on the display, (column . row), or NIL when it is hidden."
  (let* ((window (lem:current-window))
         (view (lem:window-view window))
         (cursor (view:view-cursor view)))
    (when (and cursor (not (lem:window-cursor-invisible-p window)))
      (cons (+ (view:view-x view) (car cursor))
            (+ (view:view-y view) (cdr cursor))))))

(defun make-display-frame (implementation)
  "The frame of what the views show now: the floating windows above the others.
Only the views of the current frame's windows: those of the other frames of
frame-multiplexer keep their views, which would cover the current frame's."
  (let ((views (stable-sort (remove-if-not (lambda (view)
                                             (lem:get-frame-of-window (view:view-window view)))
                                           (stele-views implementation))
                            #'<
                            :key (lambda (view)
                                   (if (eq :floating (view:view-kind view)) 1 0))))
        (rule (list :mix :foreground :background *rule-share*)))
    (screen:make-frame :snapshots (mapcar #'snapshot-view views)
                       :foreground (stele-foreground implementation)
                       :background (stele-background implementation)
                       :cursor (cursor-position)
                       :current (lem:window-view (lem:current-window))
                       :cursor-type (stele-cursor-type implementation)
                       :separator (cons rule :background)
                       :border rule
                       :tabs (tab-backgrounds))))

(defun tab-backgrounds ()
  "The backgrounds of the tabs of frame-multiplexer, (active . other)."
  (flet ((background (attribute)
           (nth-value 1 (view:attribute-colors attribute))))
    (cons (background 'lem/frame-multiplexer:frame-multiplexer-active-frame-name-attribute)
          (background 'lem/frame-multiplexer:frame-multiplexer-frame-name-attribute))))

(defmethod lem-if:js-eval ((implementation stele) view code &key wait)
  (screen:js-eval (stele-screen implementation) view code :wait wait))

(defmethod lem-if:update-display ((implementation stele))
  (screen:publish-frame (stele-screen implementation)
                        (make-display-frame implementation)))

;;; Fonts

(defun change-font (&rest arguments &key family size)
  "Draw with the font FAMILY at SIZE px from now on (the cells change size,
so the display is laid out again)."
  (declare (ignore family size))
  (let ((screen (current-screen)))
    (screen:post-to-screen screen
                           (lambda () (apply #'screen:change-font screen arguments)))))

(defmethod lem-if:get-font ((implementation stele))
  (let ((screen (stele-screen implementation)))
    (values (screen:screen-font-family screen)
            (screen:screen-font-size screen))))

(defmethod lem-if:set-font-name ((implementation stele) font-name)
  (setf (lem:config :stele-font-family) font-name)
  (change-font :family font-name))

(defmethod lem-if:set-font-size ((implementation stele) size)
  (setf (lem:config :stele-font-size) size)
  (change-font :size size))

(defmethod lem-if:increase-font-size ((implementation stele))
  (lem-if:set-font-size implementation
                        (1+ (screen:screen-font-size (stele-screen implementation)))))

(defmethod lem-if:decrease-font-size ((implementation stele))
  (let ((size (screen:screen-font-size (stele-screen implementation))))
    (when (< 4 size)
      (lem-if:set-font-size implementation (1- size)))))

;;; The clipboard

#-lem-minimal-build
(defmethod lem-color-preview:invoke-color-picker ((implementation stele) callback)
  ;; color-preview's click on a color: the color chosen in the page's
  ;; dialog replaces it
  (screen:prompt-for-color (stele-screen implementation)
                           (lambda (color)
                             (let ((color (and color (lem:parse-color color))))
                               (when color
                                 (lem:send-event (lambda () (funcall callback color))))))))

(defmethod lem-if:clipboard-paste ((implementation stele))
  (screen:call-on-screen (stele-screen implementation) #'platform:clipboard-text))

(defmethod lem-if:clipboard-copy ((implementation stele) text)
  (screen:post-to-screen (stele-screen implementation)
                         (lambda () (platform:set-clipboard-text text))))

(pushnew :lem-stele *features*)
