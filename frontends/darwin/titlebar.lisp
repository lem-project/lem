(defpackage :lem-darwin/titlebar
  (:use :cl)
  (:export :set-transparent-titlebar
           :titlebar-metrics
           :window-origin
           :double-click-action
           :perform-titlebar-double-click
           :dispatch-titlebar-double-click
           :*titlebar-double-click-hook*))
(in-package :lem-darwin/titlebar)

;;; A Cocoa window whose title bar is drawn by the frontend, as Zed's is.
;;;
;;; The window's content is made to reach under its title bar, which is
;;; made transparent and untitled, so that only the window controls (the
;;; traffic lights) are left of it, over the frontend's own bar.  The
;;; strip the title bar took still moves the window when dragged, and
;;; still passes clicks on to the content.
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

(defvar *titlebar-double-click-hook* nil
  "A function called on the main thread after a queued title bar
double-click acted (see dispatch-titlebar-double-click), with the action it
took (see double-click-action) and the window's origin then (see
window-origin), or NIL.  A frontend sets it to tell a move of the window by
a zoom from a drag.")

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
         (if (and (plusp has-origin)
                  (not (equal (list x y) (window-origin nswindow))))
             (log:debug "No title bar double-click: the window moved")
             (let ((action (perform-titlebar-double-click nswindow)))
               (when (and action *titlebar-double-click-hook*)
                 (handler-case
                     (funcall *titlebar-double-click-hook* action (window-origin nswindow))
                   (error (e)
                     (log:error "Failed to run the title bar double-click hook: ~A" e))))))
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
(defun window-origin (nswindow)
  "NIL: a Cocoa window's frame is only read on macOS (arm64)."
  (declare (ignore nswindow))
  nil)
)

(defun double-click-action (setting)
  "Return what a double-click on a window's title bar does for SETTING,
the AppleActionOnDoubleClick user default, or NIL if it is unset: :zoom,
:minimize, or NIL for nothing.  Unset, macOS zooms."
  (cond ((null setting) :zoom)
        ((member setting '("Maximize" "Fill" "Zoom") :test #'string-equal) :zoom)
        ((string-equal setting "Minimize") :minimize)
        (t nil)))
