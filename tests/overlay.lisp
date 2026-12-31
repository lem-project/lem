(defpackage :lem-tests/overlay
  (:use :cl :rove :lem-tests/utilities)
  (:import-from :lem-fake-interface
                :with-fake-interface))
(in-package :lem-tests/overlay)

(defun count-points (buffer)
  "Return the number of points registered in BUFFER.
Uses an internal symbol, as these tests are about points left behind there, and
no exported function lists them."
  (length (lem/buffer/internal::buffer-points buffer)))

(deftest temporary-overlays-leave-no-points-in-the-buffer
  (with-fake-interface ()
    (with-testing-buffer (buffer (lem:make-buffer "overlay test"))
      (lem:insert-string (lem:buffer-point buffer) "hello")
      (let ((count (count-points buffer))
            (start (lem:buffer-start-point buffer))
            (end (lem:buffer-end-point buffer)))
        (let ((overlay (lem:make-overlay start end 'lem:region :temporary t)))
          (ok (= count (count-points buffer)))
          (ok (lem:point= start (lem:overlay-start overlay)))
          (ok (lem:point= end (lem:overlay-end overlay))))
        (lem:make-line-endings-overlay start end 'lem:region :text "text" :temporary t)
        (ok (= count (count-points buffer)))))))

(deftest other-overlays-follow-edits-until-deleted
  (with-fake-interface ()
    (with-testing-buffer (buffer (lem:make-buffer "overlay test"))
      (lem:insert-string (lem:buffer-point buffer) "hello")
      (let ((count (count-points buffer)))
        (lem:with-point ((start (lem:buffer-start-point buffer))
                         (end (lem:buffer-start-point buffer)))
          (lem:character-offset start 1)
          (lem:character-offset end 3)
          (let ((overlay (lem:make-overlay start end 'lem:region)))
            (lem:insert-string (lem:buffer-start-point buffer) "ab")
            (ok (= 3 (lem:point-charpos (lem:overlay-start overlay))))
            (ok (= 5 (lem:point-charpos (lem:overlay-end overlay))))
            (lem:delete-overlay overlay)
            (ok (= count (count-points buffer)))))))))
