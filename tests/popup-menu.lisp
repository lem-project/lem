(defpackage :lem-tests/popup-menu
  (:use :cl :rove)
  (:import-from :lem-fake-interface
                :with-fake-interface))
(in-package :lem-tests/popup-menu)

(defun popup-menu-window ()
  (find-if (lambda (window) (typep window 'lem/popup-window::popup-window))
           (lem:frame-floating-windows (lem:current-frame))))

(defun click (window x y)
  "Press the first button at cell X, Y of WINDOW."
  (lem-core::handle-button-1 window x y 1))

(deftest clicking-an-item-selects-it
  (lem:with-current-buffers ()
    (with-fake-interface ()
      (let* ((chosen '())
             (menu (lem:display-popup-menu '("alpha" "beta" "gamma-ray")
                                           :print-spec #'princ-to-string
                                           :action-callback (lambda (item) (push item chosen))))
             (window (popup-menu-window)))
        (ok window)
        (click window 1 1)
        (ok (equal '("beta") chosen) "the item clicked is chosen")
        (ok (equal "beta" (lem/popup-menu:get-focus-item menu))
            "and has the focus, as if moved to with the keyboard")
        (click window 7 0)
        (ok (equal "alpha" (first chosen)) "right of a short item's text too")
        (lem:popup-menu-quit menu)))))

(deftest a-print-spec-s-own-click-is-kept
  (lem:with-current-buffers ()
    (with-fake-interface ()
      (let* ((clicked nil)
             (chosen '())
             (menu (lem:display-popup-menu
                    '("alpha")
                    :print-spec (lambda (item) item)
                    :action-callback (lambda (item) (push item chosen))))
             (window (popup-menu-window))
             (buffer (lem:window-buffer window)))
        (lem:with-point ((start (lem:buffer-start-point buffer))
                         (end (lem:buffer-end-point buffer)))
          (lem:put-text-property start end :click-callback
                                 (lambda (window point)
                                   (declare (ignore window point))
                                   (setf clicked t))))
        (click window 1 0)
        (ok clicked)
        (ok (null chosen))
        (lem:popup-menu-quit menu)))))

(defun press (x y)
  "Press the first button at cell X, Y of the frame, as a frontend does."
  (lem-core::handle-mouse-event
   (make-instance 'lem-core::mouse-button-down
                  :button :button-1 :x x :y y :pixel-x nil :pixel-y nil :clicks 1)))

(deftest a-menu-over-a-modeline-takes-the-click
  (lem:with-current-buffers ()
    (with-fake-interface ()
      (let ((top (lem:current-window)))
        (lem:split-window-vertically top)
        (lem:with-point ((p (lem:current-point)))
          (lem:insert-string p (format nil "~{~A~%~}" (alexandria:iota 100))))
        (lem:move-to-line (lem:current-point) (1- (lem:window-height-without-modeline top)))
        (lem:window-see top)
        (lem:redraw-display)
        (let* ((chosen '())
               (menu (lem:display-popup-menu (loop :for i :below 5 :collect (format nil "item-~A" i))
                                             :print-spec #'princ-to-string
                                             :action-callback (lambda (item) (push item chosen))))
               (window (popup-menu-window))
               (modeline-y (+ (lem:window-y top) (lem:window-height top) -1))
               (x (1+ (lem:window-x window))))
          (lem:redraw-display)
          (ok (<= (lem:window-y window) modeline-y (+ (lem:window-y window) (lem:window-height window) -1))
              "the menu covers the top window's modeline")
          (ok (eq :horizontal (lem-core:focus-separator-position (lem:current-frame) x modeline-y))
              "which is a separator")
          (press x modeline-y)
          (ok (equal (list (format nil "item-~A" (- modeline-y (lem:window-y window))))
                     chosen)
              "a press there chooses the menu's item instead of dragging it")
          (lem:popup-menu-quit menu))))))

(defun move-mouse (x y)
  "Move the mouse, no button held, to cell X, Y of the frame."
  (lem-core::handle-mouse-event
   (make-instance 'lem-core::mouse-motion
                  :button nil :x x :y y :pixel-x nil :pixel-y nil)))

(deftest hovering-an-item-highlights-it
  (lem:with-current-buffers ()
    (with-fake-interface ()
      (let* ((chosen '())
             (menu (lem:display-popup-menu '("alpha" "beta" "gamma-ray")
                                           :print-spec #'princ-to-string
                                           :action-callback (lambda (item) (push item chosen))))
             (window (popup-menu-window)))
        (lem:redraw-display)
        (move-mouse (1+ (lem:window-x window)) (+ 2 (lem:window-y window)))
        (ok (equal "gamma-ray" (lem/popup-menu:get-focus-item menu))
            "the item under the mouse has the focus")
        (move-mouse (+ 7 (lem:window-x window)) (+ 1 (lem:window-y window)))
        (ok (equal "beta" (lem/popup-menu:get-focus-item menu))
            "right of a short item's text too")
        (ok (null chosen) "and is not chosen")
        (lem:popup-menu-select menu)
        (ok (equal '("beta") chosen) "until Return, which chooses it")
        (lem:popup-menu-quit menu)))))

(deftest leaving-the-menu-clears-the-hover
  (lem:with-current-buffers ()
    (with-fake-interface ()
      (let* ((menu (lem:display-popup-menu '("alpha" "beta" "gamma-ray")
                                           :print-spec #'princ-to-string
                                           :action-callback #'identity))
             (window (popup-menu-window)))
        (lem:redraw-display)
        (lem:popup-menu-down menu)
        (ok (equal "beta" (lem/popup-menu:get-focus-item menu)) "the keyboard's item")
        (move-mouse (1+ (lem:window-x window)) (+ 2 (lem:window-y window)))
        (ok (equal "gamma-ray" (lem/popup-menu:get-focus-item menu)) "hovered")
        (move-mouse (1+ (lem:window-x window)) (lem:window-y window))
        (ok (equal "alpha" (lem/popup-menu:get-focus-item menu)) "hovered another")
        (move-mouse 0 (1- (lem:display-height)))
        (ok (equal "beta" (lem/popup-menu:get-focus-item menu))
            "leaving gives the focus back to the keyboard's item")
        (move-mouse (1+ (lem:window-x window)) (+ 2 (lem:window-y window)))
        (lem-core::note-window-under-mouse nil)
        (ok (equal "beta" (lem/popup-menu:get-focus-item menu))
            "so does leaving the editor, for the frontend's own UI")
        (move-mouse (1+ (lem:window-x window)) (+ 2 (lem:window-y window)))
        (lem:popup-menu-up menu)
        (move-mouse 0 (1- (lem:display-height)))
        (ok (equal "beta" (lem/popup-menu:get-focus-item menu))
            "a key pressed while hovering moves the focus for good")
        (lem:popup-menu-quit menu)))))
