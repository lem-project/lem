(defpackage :lem-sdl3/tests/ui-scrollbar
  (:use :cl :rove)
  (:local-nicknames (:scrollbar :lem-sdl3/ui-scrollbar)
                    (:git :lem-sdl3/ui-git)))
(in-package :lem-sdl3/tests/ui-scrollbar)

(deftest the-thumb-shows-the-part-of-the-buffer-in-view
  ;; 100 lines in view of 301: the range is 400 lines, so a quarter.
  (multiple-value-bind (y height) (scrollbar:thumb-extent 1 100 301 800)
    (ok (= y 0) "at the top")
    (ok (= height 200) "a quarter of the track"))
  (multiple-value-bind (y height) (scrollbar:thumb-extent 301 100 301 800)
    (ok (= (+ y height) 800) "at the end, the last line at the top"))
  (ok (= 16 (nth-value 1 (scrollbar:thumb-extent 1 10 100000 800))) "never too small to grab"))

(deftest dragging-the-thumb-maps-back-to-lines
  (multiple-value-bind (y height) (scrollbar:thumb-extent 151 100 301 800)
    (ok (= 151 (scrollbar:line-at y 100 301 800 height)) "where the thumb is")
    (ok (= 1 (scrollbar:line-at -50 100 301 800 height)) "not above the first line")
    (ok (= 301 (scrollbar:line-at 5000 100 301 800 height)) "nor past the last")))

(deftest the-minimap-scrolls-with-the-window
  (ok (= 1 (scrollbar:minimap-first-line 50 40 300 400)) "a short buffer fits")
  (ok (= 1 (scrollbar:minimap-first-line 1 40 1040 400)) "at the top, its top")
  (ok (= 641 (scrollbar:minimap-first-line 1001 40 1040 400)) "at the end, its end"))

(deftest git-diff-hunks
  (ok (equal (git:parse-hunks (format nil "diff --git a/x b/x~%@@ -3,0 +4,2 @@ foo~%+a~%+b~%@@ -10 +12 @@~%-c~%+d~%@@ -20,3 +21,0 @@~%"))
             '((:added 4 2) (:modified 12 1) (:deleted 21 0)))))

(deftest the-pointer-leaving-the-scrollbars
  ;; :leave comes with no position, when the pointer moves off a scrollbar
  ;; onto the editor.
  (let ((scrollbars (make-instance 'lem-sdl3/ui-scrollbar::scrollbars)))
    (setf (lem-sdl3/ui-scrollbar::scrollbars-bars scrollbars)
          (list (list :window nil :track '(1832 117 10 1207) :thumb '(1832 117 10 100))))
    (ok (null (lem-sdl3/chrome:surface-mouse-event scrollbars :leave nil nil nil))
        "is handled")
    (ok (null (lem-sdl3/ui-scrollbar::scrollbars-hovered scrollbars))
        "and hovers no bar")))
