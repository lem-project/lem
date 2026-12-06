;;;; dashboard.lisp — the image of the dashboard's splash
;;;;
;;;; The splash of the dashboard (lem-dashboard) shows an image in place of
;;;; its text when the frontend draws images: the default one, Lem's logo
;;;; in place of its ASCII art.  The image is a line of its own, centered,
;;;; that takes several rows (view.lisp).  It is loaded once, in the
;;;; background: until then its rows are left blank, and the dashboard is
;;;; drawn again when it is there, or with the text if it cannot be loaded.

(defpackage :lem-stele/dashboard
  (:use :cl)
  (:local-nicknames (:stele :lem-stele)
                    (:view :lem-stele/view))
  (:export :*splash-image-rows*))
(in-package :lem-stele/dashboard)

(defvar *splash-image-rows* 10
  "The rows that the image of the dashboard's splash takes at most: fewer in
a window less than three times as high, and no more than its px.")

(defvar *splash-images* (make-hash-table :test 'equal)
  "The images of the dashboard's splash, which are loaded once: the name of
the file -> the image (a view:image), :loading or :failed.  The editor
thread's.")

(defun splash-image (file)
  "The image of FILE: a view:image once it is loaded, :loading while it is
(the dashboard is drawn again when it is), or :failed."
  (let ((name (namestring file)))
    (or (gethash name *splash-images*)
        (progn
          (stele:load-image name
                            (lambda (image &optional message)
                              (declare (ignore message))
                              (setf (gethash name *splash-images*) (or image :failed))
                              (lem-dashboard:refresh-dashboard)
                              ;; (an event of send-event is not followed by a redisplay)
                              (lem:redraw-display)))
          (setf (gethash name *splash-images*) :loading)))))

(defun splash-rows (window)
  "The rows that the image of the splash takes at most in WINDOW."
  (max 1 (min *splash-image-rows* (floor (lem:window-height window) 3))))

(defun splash-image-cells (image window)
  "The cells (columns and rows, fractions) that IMAGE is drawn in on the
dashboard in WINDOW: its shape, at most SPLASH-ROWS high and the window
wide, and no larger than its px."
  (multiple-value-bind (cell-width cell-height) (stele:cell-size)
    (let* ((ratio (/ (view:image-width image) (max 1 (view:image-height image))))
           (height (min (view:image-height image)
                        (* (splash-rows window) cell-height)
                        (/ (* (lem:window-width window) cell-width) (max ratio 1/1000))))
           (width (* height ratio)))
      (values (rationalize (/ width cell-width))
              (rationalize (/ height cell-height))))))

(defmethod lem-dashboard:insert-splash-image ((implementation stele:stele) point file)
  "The image is drawn once it is loaded; until then a line as high as the
image may be takes its place, so that what is below does not move much."
  (let ((image (splash-image file))
        (window (lem:current-window)))
    (unless (eq image :failed)
      (multiple-value-bind (columns rows)
          (if (view:image-p image)
              (splash-image-cells image window)
              (values 1 (splash-rows window)))
        (lem:insert-string point
                           (make-string (max 0 (floor (- (lem:window-width window) columns) 2))
                                        :initial-element #\Space))
        ;; an image that is not a view:image (:loading) leaves the cells blank
        (lem:insert-string point " "
                           :attribute (lem:make-attribute
                                       :plist (list :image image :width columns :height rows))))
      t)))
