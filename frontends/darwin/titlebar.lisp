(defpackage :lem-darwin/titlebar
  (:use :cl)
  (:export :set-transparent-titlebar
           :titlebar-metrics
           :window-origin
           :window-stayed-p
           :drag-window
           :left-button-down-p
           :refuse-window-drag
           :double-click-action
           :perform-titlebar-double-click
           :dispatch-titlebar-double-click))
(in-package :lem-darwin/titlebar)

(defvar *drag-refused-windows* '()
  "The windows that refuse-window-drag stops macOS dragging from their
content while they are key: a registry, as the Objective-C method that
reads it is called by AppKit, with no argument of Lem's.")

(defvar *view-can-move-window* '()
  "An alist from each content view class whose mouseDownCanMoveWindow
refuse-window-drag replaced to the implementation it had before.")

;;; A Cocoa window whose title bar is drawn by the frontend, as Zed's is.
;;;
;;; The window's content is made to reach under its title bar, which is
;;; made transparent and untitled, so that only the window controls (the
;;; traffic lights) are left of it, over the frontend's own bar.  The
;;; strip the title bar took still moves the window when dragged, and
;;; still passes clicks on to the content.  A frontend that tells clicks on
;;; its bar from drags of it stops that instead, with refuse-window-drag,
;;; and starts the drag itself, with drag-window, so that it knows for sure
;;; whether a press dragged the window, which macOS may otherwise tell only
;;; after the press is over.  The window stays movable: macOS's own moves
;;; of it, such as tiling, still work.
;;;
;;; The title bar's height and the room the controls take are read from
;;; the window, as rectangles, so that the frontend's bar can be just as
;;; high, with the controls centred in it, and start after them.  NSRect
;;; comes back by value, which plain CFFI calls cannot take; libffi can,
;;; and cl-objc brings it in, so this is for macOS on arm64 only, as
;;; cl-objc is.  Elsewhere these do nothing.
;;;
;;; A double-click on the window's own title bar zooms or minimizes it, as
;;; the user chose in System Settings.  The frontend's bar is the window's
;;; content, so macOS does not do that there: the frontend does it, with
;;; dispatch-titlebar-double-click, as Zed does.  It is queued on the main
;;; dispatch queue, not run while the caller waits: macOS animates a zoom
;;; in a loop of its own on the main thread, and the frontend redraws each
;;; step of it with its editor thread, which must not be the one waiting.

#+(and darwin arm64)
(progn

(cffi:defcstruct ns-point (x :double) (y :double))
(cffi:defcstruct ns-size (width :double) (height :double))
(cffi:defcstruct ns-rect (origin (:struct ns-point)) (size (:struct ns-size)))
(cffi:defcstruct queued-double-click
  "What dispatch-titlebar-double-click hands to the main dispatch queue."
  (nswindow :pointer)
  (has-origin :int)
  (x :double)
  (y :double))

(defconstant +full-size-content-view+ (ash 1 15)
  "NSWindowStyleMaskFullSizeContentView.")

(defconstant +zoom-button+ 2 "NSWindowZoomButton.")

(defun selector (name)
  "Return the Objective-C selector named NAME."
  (cffi:foreign-funcall "sel_registerName" :string name :pointer))

(defun send-rect (object selector-name)
  "Send OBJECT the message SELECTOR-NAME, which returns an NSRect, and
return it as values X, Y, WIDTH and HEIGHT."
  (let ((rect (cffi:foreign-funcall "objc_msgSend"
                                    :pointer object
                                    :pointer (selector selector-name)
                                    (:struct ns-rect))))
    ;; CFFI gives a struct as a plist keyed by its slots' names.
    (let ((origin (getf rect 'origin))
          (size (getf rect 'size)))
      (values (getf origin 'x) (getf origin 'y)
              (getf size 'width) (getf size 'height)))))

(defun null-window-p (nswindow)
  "Return true if NSWINDOW is NIL or a null pointer."
  (or (null nswindow) (cffi:null-pointer-p nswindow)))

(defun window-button (nswindow which)
  (cffi:foreign-funcall "objc_msgSend"
                        :pointer nswindow
                        :pointer (selector "standardWindowButton:")
                        :long which
                        :pointer))

(defun change-titlebar (nswindow mask transparent)
  "Give NSWINDOW, whose style mask is MASK, a transparent title bar under
which its content reaches, or its own title bar back."
  (cffi:foreign-funcall "objc_msgSend"
                        :pointer nswindow
                        :pointer (selector "setStyleMask:")
                        :unsigned-long (if transparent
                                           (logior mask +full-size-content-view+)
                                           (logandc2 mask +full-size-content-view+))
                        :void)
  (cffi:foreign-funcall "objc_msgSend"
                        :pointer nswindow
                        :pointer (selector "setTitlebarAppearsTransparent:")
                        :bool transparent
                        :void)
  ;; NSWindowTitleHidden or NSWindowTitleVisible.
  (cffi:foreign-funcall "objc_msgSend"
                        :pointer nswindow
                        :pointer (selector "setTitleVisibility:")
                        :long (if transparent 1 0)
                        :void))

(defun set-transparent-titlebar (nswindow transparent)
  "Make NSWINDOW's content reach under its title bar, which is left
transparent and untitled, its controls over the content, when TRANSPARENT;
otherwise give it its own title bar back.  Must be called on the main
thread.  Does nothing if NSWINDOW is already so, so it may be called
often: macOS gives a window its title bar back when it leaves full screen.
Returns true, or NIL if NSWINDOW is null or the change fails."
  (unless (null-window-p nswindow)
    ;; Errors are logged, not signaled: this runs on the main thread, in
    ;; the middle of the native event loop.
    (handler-case
        (let ((mask (cffi:foreign-funcall "objc_msgSend"
                                          :pointer nswindow
                                          :pointer (selector "styleMask")
                                          :unsigned-long)))
          (unless (eq (logtest mask +full-size-content-view+) (and transparent t))
            (change-titlebar nswindow mask transparent))
          t)
      (error (e)
        (log:error "Failed to change the window's title bar: ~A" e)
        nil))))

(defconstant +left-mouse-down+ 1 "NSEventTypeLeftMouseDown.")
(defconstant +left-mouse-dragged+ 6 "NSEventTypeLeftMouseDragged.")

(cffi:defcallback view-can-move-window :char ((view :pointer) (command :pointer))
  ;; The mouseDownCanMoveWindow of a content view refuse-window-drag
  ;; replaced: NO for a window it refuses while that window is key, else
  ;; what the view's class answered before.
  (let ((nswindow (cffi:foreign-funcall "objc_msgSend"
                                        :pointer view
                                        :pointer (selector "window")
                                        :pointer)))
    (if (and (member nswindow *drag-refused-windows* :test #'cffi:pointer-eq)
             (cffi:foreign-funcall "objc_msgSend"
                                   :pointer nswindow
                                   :pointer (selector "isKeyWindow")
                                   :bool))
        0
        (let ((original (replaced-implementation
                         (cffi:foreign-funcall "object_getClass" :pointer view :pointer))))
          (if original
              (cffi:foreign-funcall-pointer original () :pointer view :pointer command :char)
              1)))))

(defun replaced-implementation (class)
  "Return the mouseDownCanMoveWindow that CLASS, or the nearest of its
superclasses whose method refuse-window-drag replaced, had before, or NIL."
  (loop :for c := class :then (cffi:foreign-funcall "class_getSuperclass" :pointer c :pointer)
        :until (cffi:null-pointer-p c)
        :do (alexandria:when-let ((entry (assoc c *view-can-move-window* :test #'cffi:pointer-eq)))
              (return (cdr entry)))))

(defun refuse-window-drag (nswindow refuse)
  "Stop macOS dragging NSWINDOW from its content, the strip its title bar
took included, while it is key, if REFUSE; otherwise let it again.  In the
background it still drags, as the press that brings the window forward is
not passed on.  The window stays movable otherwise, by drag-window, by its
own title bar and by macOS, as when tiling.  Must be called on the main
thread.  Returns true, or NIL if NSWINDOW is null or it fails."
  (unless (null-window-p nswindow)
    (handler-case
        (let* ((view (cffi:foreign-funcall "objc_msgSend"
                                           :pointer nswindow
                                           :pointer (selector "contentView")
                                           :pointer))
               ;; The view's own class, as it reports it: object_getClass
               ;; may give a passing subclass, as key-value observing makes.
               (class (cffi:foreign-funcall "objc_msgSend"
                                            :pointer view
                                            :pointer (selector "class")
                                            :pointer)))
          ;; Once per class, and not for one that inherits the replacement
          ;; already, as a subclass made later of a replaced one does: its
          ;; method before would be the replacement itself.
          (unless (cffi:pointer-eq (cffi:foreign-funcall "class_getMethodImplementation"
                                                         :pointer class
                                                         :pointer (selector "mouseDownCanMoveWindow")
                                                         :pointer)
                                   (cffi:callback view-can-move-window))
            (push (cons class (cffi:foreign-funcall "class_getMethodImplementation"
                                                    :pointer class
                                                    :pointer (selector "mouseDownCanMoveWindow")
                                                    :pointer))
                  *view-can-move-window*)
            (cffi:foreign-funcall "class_replaceMethod"
                                  :pointer class
                                  :pointer (selector "mouseDownCanMoveWindow")
                                  :pointer (cffi:callback view-can-move-window)
                                  :string "c@:"
                                  :pointer))
          (setf *drag-refused-windows*
                (if refuse
                    (adjoin nswindow *drag-refused-windows* :test #'cffi:pointer-eq)
                    (remove nswindow *drag-refused-windows* :test #'cffi:pointer-eq)))
          t)
      (error (e)
        (log:error "Failed to ~:[let~;stop~] macOS drag the window: ~A" refuse e)
        nil))))

(defun left-button-down-p ()
  "Return true if the left mouse button is down now, not as the events so
far tell: SDL may hand on a motion after the release that followed it."
  (logtest 1 (cffi:foreign-funcall "objc_msgSend"
                                   :pointer (cffi:foreign-funcall "objc_getClass"
                                                                  :string "NSEvent"
                                                                  :pointer)
                                   :pointer (selector "pressedMouseButtons")
                                   :unsigned-long)))

(defun current-mouse-event (nswindow)
  "Return the event the application is handling if it is a press or a drag
of the left button, else a left drag made for NSWINDOW where the pointer is
now, or a null pointer if none can be made.  SDL handles its events after
the application has, so the event at hand is seldom the mouse's."
  (let* ((app (cffi:foreign-funcall "objc_msgSend"
                                    :pointer (cffi:foreign-funcall "objc_getClass"
                                                                   :string "NSApplication"
                                                                   :pointer)
                                    :pointer (selector "sharedApplication")
                                    :pointer))
         (event (cffi:foreign-funcall "objc_msgSend"
                                      :pointer app
                                      :pointer (selector "currentEvent")
                                      :pointer)))
    (if (and (not (cffi:null-pointer-p event))
             (member (cffi:foreign-funcall "objc_msgSend"
                                           :pointer event
                                           :pointer (selector "type")
                                           :unsigned-long)
                     (list +left-mouse-down+ +left-mouse-dragged+)))
        event
        (let ((location (cffi:foreign-funcall "objc_msgSend"
                                              :pointer nswindow
                                              :pointer (selector "mouseLocationOutsideOfEventStream")
                                              (:struct ns-point)))
              (uptime (cffi:foreign-funcall "objc_msgSend"
                                            :pointer (cffi:foreign-funcall
                                                      "objc_msgSend"
                                                      :pointer (cffi:foreign-funcall "objc_getClass"
                                                                                     :string "NSProcessInfo"
                                                                                     :pointer)
                                                      :pointer (selector "processInfo")
                                                      :pointer)
                                            :pointer (selector "systemUptime")
                                            :double)))
          (cffi:foreign-funcall
           "objc_msgSend"
           :pointer (cffi:foreign-funcall "objc_getClass" :string "NSEvent" :pointer)
           :pointer (selector "mouseEventWithType:location:modifierFlags:timestamp:windowNumber:context:eventNumber:clickCount:pressure:")
           :unsigned-long +left-mouse-dragged+
           (:struct ns-point) location
           :unsigned-long 0
           :double uptime
           :long (cffi:foreign-funcall "objc_msgSend"
                                       :pointer nswindow
                                       :pointer (selector "windowNumber")
                                       :long)
           :pointer (cffi:null-pointer)
           :long 0
           :long 1
           :float 1.0
           :pointer)))))

(defun drag-window (nswindow)
  "Drag NSWINDOW with the mouse until the left button is released, as a drag
of its own title bar does, if the button is down.  Must be called on the
main thread.  Returns true if it dragged, or NIL if NSWINDOW is null, the
button is up or it fails."
  (unless (null-window-p nswindow)
    (handler-case
        (let ((event (and (left-button-down-p) (current-mouse-event nswindow))))
          (unless (or (null event) (cffi:null-pointer-p event))
            (cffi:foreign-funcall "objc_msgSend"
                                  :pointer nswindow
                                  :pointer (selector "performWindowDragWithEvent:")
                                  :pointer event
                                  :void)
            t))
      (error (e)
        (log:error "Failed to drag the window: ~A" e)
        nil))))

(defun ns-string (string)
  "Return an autoreleased NSString holding STRING."
  (cffi:foreign-funcall "objc_msgSend"
                        :pointer (cffi:foreign-funcall "objc_getClass" :string "NSString" :pointer)
                        :pointer (selector "stringWithUTF8String:")
                        :string string
                        :pointer))

(defun user-default (key)
  "Return the string user default KEY, from the application's domain or
the global one, or NIL if it is unset."
  (let* ((defaults (cffi:foreign-funcall "objc_msgSend"
                                         :pointer (cffi:foreign-funcall "objc_getClass"
                                                                        :string "NSUserDefaults"
                                                                        :pointer)
                                         :pointer (selector "standardUserDefaults")
                                         :pointer))
         (value (cffi:foreign-funcall "objc_msgSend"
                                      :pointer defaults
                                      :pointer (selector "stringForKey:")
                                      :pointer (ns-string key)
                                      :pointer)))
    (unless (cffi:null-pointer-p value)
      (cffi:foreign-funcall "objc_msgSend"
                            :pointer value
                            :pointer (selector "UTF8String")
                            :string))))

(defun perform-titlebar-double-click (nswindow)
  "Do to NSWINDOW what a double-click on its title bar does, as the user
set it in System Settings (see double-click-action): zoom it, minimize it
or nothing.  Nothing in full screen, where the window has no title bar, as
macOS does.  Must be called on the main thread.  Returns the action, or NIL
if there is none, NSWINDOW is null or it fails."
  (unless (null-window-p nswindow)
    (handler-case
        (let* ((action (and (titlebar-metrics nswindow)
                            (double-click-action (user-default "AppleActionOnDoubleClick"))))
               (selector-name (case action
                                (:zoom "performZoom:")
                                (:minimize "performMiniaturize:"))))
          (when selector-name
            (cffi:foreign-funcall "objc_msgSend"
                                  :pointer nswindow
                                  :pointer (selector selector-name)
                                  :pointer (cffi:null-pointer)
                                  :void))
          action)
      (error (e)
        (log:error "Failed to act on a double-click on the title bar: ~A" e)
        nil))))

(cffi:defcallback titlebar-double-click-on-main-thread :void ((queued :pointer))
  ;; A dispatch_async_f work function; QUEUED and the window it holds, which
  ;; is retained, are dispatch-titlebar-double-click's.
  (cffi:with-foreign-slots ((nswindow has-origin x y) queued (:struct queued-double-click))
    (unwind-protect
         ;; The window may have moved after the release was handled, if
         ;; macOS applied a drag of it late: then the press was a drag.
         (if (window-stayed-p (and (plusp has-origin) (list x y))
                              (window-origin nswindow))
             (perform-titlebar-double-click nswindow)
             (log:debug "No title bar double-click: the window moved"))
      (cffi:foreign-funcall "CFRelease" :pointer nswindow :void)
      (cffi:foreign-free queued))))

(defun dispatch-titlebar-double-click (nswindow &optional press-origin)
  "Queue perform-titlebar-double-click for NSWINDOW on the main dispatch
queue and return at once.  PRESS-ORIGIN, as window-origin gave it at the
second press, if given: nothing is done if the window is elsewhere by the
time it runs.  Safe to call from any thread; NSWINDOW is retained until it
runs.  Returns true, or NIL if NSWINDOW is null."
  (unless (null-window-p nswindow)
    (let ((queued (cffi:foreign-alloc '(:struct queued-double-click))))
      (cffi:with-foreign-slots ((has-origin x y) queued (:struct queued-double-click))
        (setf has-origin (if press-origin 1 0)
              x (if press-origin (float (first press-origin) 1d0) 0d0)
              y (if press-origin (float (second press-origin) 1d0) 0d0)))
      (setf (cffi:foreign-slot-value queued '(:struct queued-double-click) 'nswindow)
            (cffi:foreign-funcall "CFRetain" :pointer nswindow :pointer))
      (cffi:foreign-funcall "dispatch_async_f"
                            :pointer (cffi:foreign-symbol-pointer "_dispatch_main_q")
                            :pointer queued
                            :pointer (cffi:callback titlebar-double-click-on-main-thread)
                            :void)
      t)))

(defun titlebar-metrics (nswindow)
  "Return the height in points of NSWINDOW's title bar and how far its
controls reach from the window's left edge, in points, or NIL if NSWINDOW
is null or has no title bar (as in full screen).  Must be called on the
main thread."
  (unless (null-window-p nswindow)
    (handler-case
        (let ((height (- (nth-value 3 (send-rect nswindow "frame"))
                         (nth-value 3 (send-rect nswindow "contentLayoutRect"))))
              (zoom (window-button nswindow +zoom-button+)))
          (when (and (plusp height) (not (cffi:null-pointer-p zoom)))
            (multiple-value-bind (x y width) (send-rect zoom "frame")
              (declare (ignore y))
              (values height (+ x width)))))
      (error (e)
        (log:error "Failed to measure the window's title bar: ~A" e)
        nil))))

(defun window-origin (nswindow)
  "Return where NSWINDOW is on the screen, as the list (X Y) of its frame's
origin in points, or NIL if NSWINDOW is null.  Read from the window itself,
so that it is right even before SDL has heard that the window moved.  Must
be called on the main thread."
  (unless (null-window-p nswindow)
    (handler-case
        (multiple-value-bind (x y) (send-rect nswindow "frame")
          (list x y))
      (error (e)
        (log:error "Failed to read the window's frame: ~A" e)
        nil))))

) ; end #+(and darwin arm64) progn

#-(and darwin arm64)
(progn
(defun set-transparent-titlebar (nswindow transparent)
  "No-op: a transparent title bar is only supported on macOS (arm64)."
  (declare (ignore nswindow transparent))
  nil)
(defun titlebar-metrics (nswindow)
  "No-op: a transparent title bar is only supported on macOS (arm64)."
  (declare (ignore nswindow))
  nil)
(defun perform-titlebar-double-click (nswindow)
  "No-op: a transparent title bar is only supported on macOS (arm64)."
  (declare (ignore nswindow))
  nil)
(defun dispatch-titlebar-double-click (nswindow &optional press-origin)
  "No-op: a transparent title bar is only supported on macOS (arm64)."
  (declare (ignore nswindow press-origin))
  nil)
(defun refuse-window-drag (nswindow refuse)
  "No-op: macOS's drag of a Cocoa window is refused only on macOS (arm64)."
  (declare (ignore nswindow refuse))
  nil)
(defun left-button-down-p ()
  "NIL: the mouse's buttons are read only on macOS (arm64)."
  nil)
(defun drag-window (nswindow)
  "NIL: the frontend drags a Cocoa window only on macOS (arm64)."
  (declare (ignore nswindow))
  nil)
(defun window-origin (nswindow)
  "NIL: a Cocoa window's frame is only read on macOS (arm64)."
  (declare (ignore nswindow))
  nil)
)

(defun window-stayed-p (press-origin origin)
  "Return true if a title bar double-click whose second press was made with
the window at PRESS-ORIGIN may act now that the window is at ORIGIN: when
PRESS-ORIGIN is NIL, as when it could not be read, or ORIGIN is the same
point.  Each origin is a list (X Y) of numbers, in the same unit; ORIGIN
NIL, unknown, is not the same point."
  (or (null press-origin)
      (and origin
           (= (length press-origin) (length origin))
           (every #'= press-origin origin))))

(defun double-click-action (setting)
  "Return what a double-click on a window's title bar does for SETTING,
the AppleActionOnDoubleClick user default, or NIL if it is unset: :zoom,
:minimize, or NIL for nothing.  Unset, macOS zooms."
  (cond ((null setting) :zoom)
        ((member setting '("Maximize" "Fill" "Zoom") :test #'string-equal) :zoom)
        ((string-equal setting "Minimize") :minimize)
        (t nil)))
