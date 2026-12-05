(defpackage :lem-stele/tests/markdown
  (:use :cl :rove)
  (:local-nicknames (:markdown :lem-stele/markdown)))
(in-package :lem-stele/tests/markdown)

;;; The parts of markdown-live-mode that need no buffer: they are internal
;;; to the mode, reached with :: on purpose (white-box tests).

(deftest a-click-lands-on-the-character-drawn-there
  ;; "# Hi": the marks hidden (0 columns), H and i twice as wide
  (let ((widths #(0 0 2 2)))
    (ok (equal '(2 t) (multiple-value-list (markdown::position-in-line widths 0 1/2))))
    (ok (equal '(3 t) (multiple-value-list (markdown::position-in-line widths 0 5/2))))
    ;; past the end of the line
    (ok (equal '(4 nil) (multiple-value-list (markdown::position-in-line widths 0 9/2))))
    ;; from the middle of a wrapped line
    (ok (equal '(3 t) (multiple-value-list (markdown::position-in-line widths 3 1/2))))))

(deftest a-line-wraps-to-the-width-of-the-window
  ;; (Lem keeps the last column of a window for the mark of a wrapped line)
  (ok (= 1 (markdown::wrapped-rows 0 10)))
  (ok (= 1 (markdown::wrapped-rows 9 10)))
  (ok (= 2 (markdown::wrapped-rows 10 10))))

(deftest code-blocks-open-and-close-with-their-fence
  (ok (equal "```" (markdown::fence-line nil "```lisp")))
  (ok (equal "~~~~" (markdown::fence-line nil "~~~~")))
  (ok (null (markdown::fence-line nil "``")))
  ;; a ``` in a block of ```` is a line of the block
  (ok (null (markdown::fence-line "````" "```")))
  (ok (equal "````" (markdown::fence-line "````" "````"))))

(deftest the-cells-of-a-table-row
  (ok (equal '((1 . 4) (5 . 10)) (markdown::table-cells "| a | bcd |")))
  (ok (equal '(2 . 3) (markdown::cell-text "| a | bcd |" '(1 . 4))))
  ;; as wide as it reads: the marks of code and emphasis hidden
  (ok (= 4 (markdown::rendered-width "`ab` **c**"))))

(deftest remote-images-can-be-turned-off
  ;; so that opening a file makes no requests to the hosts it names
  (let ((markdown:*markdown-remote-images* nil))
    (multiple-value-bind (version why) (markdown::image-version "https://example.com/a.png")
      (ok (null version))
      (ok (equal "remote images are off" why))))
  (let ((markdown:*markdown-remote-images* t))
    (ok (eq :url (markdown::image-version "https://example.com/a.png")))))

(deftest a-file-image-is-known-by-its-write-date
  ;; a missing file is not remembered (it may be made later)
  (multiple-value-bind (version why) (markdown::image-version "/no/such/dir/x.png")
    (ok (null version))
    (ok (equal "no such file" why)))
  (ok (equal '(:failed "no such file") (markdown::markdown-image "/no/such/dir/x.png")))
  (uiop:with-temporary-file (:pathname path :type "png")
    (let ((source (namestring path))
          (markdown::*markdown-images* (make-hash-table :test 'equal)))
      (ok (eql (file-write-date path) (markdown::image-version source)))
      ;; the image of an older version of the file is replaced, not kept
      ;; beside the new one
      (setf (gethash source markdown::*markdown-images*) (list :loaded :old-image 1))
      (ok (eq :loading (markdown::markdown-image source :load nil)))
      (ok (zerop (hash-table-count markdown::*markdown-images*)))
      ;; the same version is the image loaded
      (setf (gethash source markdown::*markdown-images*)
            (list :loaded :image (file-write-date path)))
      (ok (eq :image (markdown::markdown-image source :load nil))))))

(deftest tab-indents-a-line-that-does-not-fold
  ;; neither a heading nor a code block: Tab indents, as in markdown-mode
  (lem-fake-interface:with-fake-interface ()
    (lem:with-current-buffers ()
      (let ((buffer (lem:make-buffer "tab.md" :temporary t)))
        (lem:switch-to-buffer buffer)
        (lem:change-buffer-mode buffer 'lem-markdown-mode:markdown-mode)
        (lem:insert-string (lem:buffer-point buffer) "- item")
        (ok (progn (markdown::markdown-fold-or-indent) t))))))

(deftest the-scroll-commands-are-known
  ;; after them the view is left alone, even when Lem counts the cursor as
  ;; shown (a taller row counts as one): the wheel must scroll up
  (ok (markdown::scroll-command-p (lem:get-command 'lem-core/commands/window:scroll-down)))
  (ok (markdown::scroll-command-p (lem:get-command 'lem-core/commands/window:scroll-up)))
  (ng (markdown::scroll-command-p (lem:get-command 'lem:next-line)))
  (ng (markdown::scroll-command-p "The command now being executed.")))
