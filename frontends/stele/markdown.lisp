;;;; markdown.lisp — Markdown shown as it reads, while it is edited
;;;;
;;;; In a Markdown buffer, markdown-live-mode (on by default) draws the text
;;;; as a rendered document with overlays on the text, which stays as it is:
;;;; headings larger (text of other sizes, view.lisp), emphasis, code,
;;;; links, quotes, lists and tasks, rules, tables, code blocks on a
;;;; background, and images in place of ![alt](file).  The marks of Markdown
;;;; (# ** ` [ ]( ) ...) are hidden, except on the line of the cursor, where
;;;; they are shown dim to be edited (as in Obsidian's live preview).  The
;;;; overlays are made again after a command that changed the text, moved
;;;; the cursor to another line or scrolled, for the lines windows show.
;;;;
;;;; Sections under headings and code blocks fold (Lem's folds: overlays
;;;; that hide lines): Tab on a heading folds or unfolds its section, and
;;;; Shift-Tab cycles the buffer through its outline, its headings and all.

(defpackage :lem-stele/markdown
  (:use :cl)
  (:local-nicknames (:stele :lem-stele)
                    (:view :lem-stele/view))
  (:export :markdown-live-mode
           :*markdown-live-by-default*
           :*markdown-remote-images*))
(in-package :lem-stele/markdown)

;;; ---- regular expressions, made once (a string given to cl-ppcre is
;;; compiled again at each call)

(defparameter *url-scanner* (ppcre:create-scanner "^(?i)(https?|data|blob):"))
(defparameter *http-url-scanner* (ppcre:create-scanner "^(?i)https?:"))
(defparameter *code-span-scanner* (ppcre:create-scanner "(`+)(?!`)(.+?)(?<!`)\\1(?!`)"))
(defparameter *image-scanner* (ppcre:create-scanner "!\\[([^\\]]*)\\]\\(([^)\\s]+)(?:\\s+\"[^\"]*\")?\\)"))
(defparameter *link-scanner* (ppcre:create-scanner "\\[([^\\]]+)\\]\\(([^)]*)\\)"))
(defparameter *heading-scanner* (ppcre:create-scanner "^#{1,6}[ \\t]"))
(defparameter *rule-scanner* (ppcre:create-scanner "^ {0,3}([-*_])( *\\1){2,} *$"))
(defparameter *quote-scanner* (ppcre:create-scanner "^ {0,3}>"))
(defparameter *quote-mark-scanner* (ppcre:create-scanner "^ {0,3}> ?"))
(defparameter *item-scanner* (ppcre:create-scanner "^\\s*([-*+]|\\d+[.)])\\s"))
(defparameter *item-parts-scanner* (ppcre:create-scanner "^(\\s*)([-*+]|\\d+[.)])(\\s+)(\\[([ xX])\\]\\s)?"))
(defparameter *pipe-row-scanner* (ppcre:create-scanner "^\\s*\\|"))
(defparameter *pipe-delimiter-scanner* (ppcre:create-scanner "^[\\s|:-]+$"))
(defparameter *pipe-scanner* (ppcre:create-scanner "\\|"))
(defparameter *table-delimiter-scanner* (ppcre:create-scanner "^ {0,3}\\|?(\\s*:?-+:?\\s*\\|)*\\s*:?-+:?\\s*\\|?\\s*$"))
(defparameter *link-or-image-scanner* (ppcre:create-scanner "!?\\[([^\\]]*)\\]\\([^)]*\\)"))
(defparameter *task-scanner* (ppcre:create-scanner "^\\s*(?:[-*+]|\\d+[.)])\\s+\\[([ xX])\\]"))

(defvar *markdown-attributes* nil
  "(colours of the theme . plist of the attributes made for them)")

(defvar *markdown-images* (make-hash-table :test 'equal)
  "A cache of the images of all the buffers: source -> (:loaded image
version), (:loading version) or (:failed message time version), where the
version is the write date of a file (:url for a URL).")

(defparameter *image-retry-seconds* 30
  "How long an image that could not be loaded is not tried again.")

(defparameter *emphasis*
  (mapcar (lambda (entry)
            (destructuring-bind (regex attribute mark) entry
              (list (ppcre:create-scanner regex) attribute mark)))
          '(("(\\*\\*|__)(?=\\S)(.+?)(?<=\\S)\\1" :bold "**__")
            ("~~(?=\\S)(.+?)(?<=\\S)~~" :strike "~")
            ("(?<![*\\w])\\*(?=[^\\s*])(.+?)(?<=[^\\s*])\\*(?![*\\w])" :italic "*")
            ("(?<![_\\w])_(?=[^\\s_])(.+?)(?<=[^\\s_])_(?![_\\w])" :italic "_")))
  "(scanner attribute marks): the last group of SCANNER is the text, around
it the marks; it is used only on a line with one of the characters MARKS.")

(defparameter *bullets* '("•" "◦" "▪" "▫")
  "The bullets of the items of a list, by how deep it is.  One that Lem
gives two cells (•) takes the place of the marker and the space after it.")

(defparameter *fold-mark* "▹ "
  "What a folded heading or code block shows in place of its marks.")

(defparameter *heading-attributes* '(:h1 :h2 :h3 :h4 :h5 :h6))

(defvar *markdown-live-by-default* t
  "Whether Markdown buffers are shown with markdown-live-mode.")

(defvar *markdown-remote-images* nil
  "Whether images of http(s) URLs are loaded.  Off by default: opening a
Markdown file would make requests to any host it names.")

(lem:define-minor-mode markdown-live-mode
    (:name "Live"
     :description "Show Markdown as it reads, its marks on the line of the cursor."
     :keymap *markdown-live-mode-keymap*
     :enable-hook 'markdown-live-on
     :disable-hook 'markdown-live-off))

(lem:define-key *markdown-live-mode-keymap* "C-l" 'markdown-recenter)
(lem:define-key *markdown-live-mode-keymap* "C-c C-t" 'markdown-toggle-task)
(lem:define-key *markdown-live-mode-keymap* "Tab" 'markdown-fold-or-indent)
(lem:define-key *markdown-live-mode-keymap* "Shift-Tab" 'markdown-cycle-folds)

(defstruct decorator
  "What decorates a line: POINT, at the line; LINE, its number; REVEAL, true
on the line of the cursor (the marks are then shown, dim); WIDTH and ROWS,
the cells and the rows an image may take in the window; FOLDED, true when
the line begins a fold."
  point line reveal width rows folded)

(defstruct table-layout
  "The layout of a table: its FIRST-LINE and LAST-LINE; WIDTHS of its
columns, or NIL when it is not a table; ALIGNS, :left :right or :center by
column; CELLS, line -> the widths of its cells."
  first-line
  last-line
  widths
  aligns
  (cells (make-hash-table)))

;;; ---- colours and attributes, from the theme

(defun color-of (thing)
  (cond ((null thing) nil)
        ((typep thing 'lem:color) thing)
        ((stringp thing) (lem:parse-color thing))))

(defun mix-colors (a b ratio)
  "The colour RATIO of the way from A to B (colours or their names), as #rrggbb."
  (let ((a (color-of a)) (b (color-of b)))
    (cond ((and a b)
           (flet ((mix (x y) (round (+ (* x (- 1 ratio)) (* y ratio)))))
             (lem:color-to-hex-string
              (lem:make-color (mix (lem:color-red a) (lem:color-red b))
                              (mix (lem:color-green a) (lem:color-green b))
                              (mix (lem:color-blue a) (lem:color-blue b))))))
          (b (lem:color-to-hex-string b))
          (a (lem:color-to-hex-string a)))))

(defun theme-foreground (name)
  "The foreground of the attribute NAME of the theme, or NIL."
  (let ((attribute (lem:ensure-attribute name nil)))
    (and attribute (lem:attribute-foreground attribute))))

(defun make-markdown-attributes (background foreground)
  (let ((muted (mix-colors background foreground 0.6))
        (dim (mix-colors background foreground 0.35))
        (accent (or (theme-foreground 'lem:syntax-function-name-attribute) foreground)))
    (flet ((heading (scale name)
             (lem:make-attribute :foreground (or (theme-foreground name) foreground)
                                 :bold t :plist (list :scale scale))))
      (list :h1 (heading 2 'lem:syntax-keyword-attribute)
            :h2 (heading 1.6 'lem:syntax-function-name-attribute)
            :h3 (heading 1.35 'lem:syntax-type-attribute)
            :h4 (heading 1.2 'lem:syntax-variable-attribute)
            :h5 (heading 1.1 'lem:syntax-constant-attribute)
            :h6 (heading 1 'lem:syntax-builtin-attribute)
            :mark (lem:make-attribute :foreground dim)
            :bold (lem:make-attribute :bold t)
            :italic (lem:make-attribute :italic t)
            :strike (lem:make-attribute :strikethrough t :foreground muted)
            :code (lem:make-attribute
                   :foreground (or (theme-foreground 'lem:syntax-string-attribute) foreground)
                   :background (mix-colors background foreground 0.12))
            :code-block (lem:make-attribute :background (mix-colors background foreground 0.06))
            :fence (lem:make-attribute :foreground dim :plist (list :scale 0.85))
            :link (lem:make-attribute :foreground accent :underline t)
            :quote (lem:make-attribute :foreground muted :italic t)
            :quote-bar (lem:make-attribute :foreground accent :bold t)
            :bullet (lem:make-attribute :foreground accent :bold t)
            :done (lem:make-attribute :foreground muted :strikethrough t)
            :rule (lem:make-attribute :foreground dim)
            :table (lem:make-attribute :foreground dim)
            :missing (lem:make-attribute :foreground muted :italic t)
            ;; lines of a diff
            :added (lem:make-attribute :foreground (mix-colors foreground "#3fb950" 0.7)
                                       :background (mix-colors background "#3fb950" 0.12))
            :removed (lem:make-attribute :foreground (mix-colors foreground "#f85149" 0.7)
                                         :background (mix-colors background "#f85149" 0.12))
            :hunk (lem:make-attribute :foreground accent)))))

(defun theme-key ()
  "The colours of the theme: the attributes are made again when they change."
  (let ((implementation (lem:implementation)))
    (list (mix-colors nil (lem-if:get-background-color implementation) 1)
          (mix-colors nil (lem-if:get-foreground-color implementation) 1))))

(defun md-attribute (name)
  "The attribute NAME of the rendered Markdown, for the colours of the theme."
  (let ((key (theme-key)))
    (unless (equal key (car *markdown-attributes*))
      (setf *markdown-attributes* (cons key (apply #'make-markdown-attributes key))))
    (getf (cdr *markdown-attributes*) name)))

;;; ---- images of the documents

(defun url-p (string)
  (ppcre:scan *url-scanner* string))

(defun http-url-p (string)
  (ppcre:scan *http-url-scanner* string))

(defun image-source (target buffer)
  "The URL or the file of the image TARGET of a Markdown link in BUFFER."
  (let ((target (string-trim "<>" target)))
    (cond ((url-p target) target)
          ((and (plusp (length target)) (char= (char target 0) #\~))
           (namestring (merge-pathnames (string-left-trim "~/" target) (user-homedir-pathname))))
          (t (namestring (merge-pathnames target (or (lem:buffer-directory buffer)
                                                     (user-homedir-pathname))))))))

(defun image-version (source)
  "The version of the image of SOURCE (the write date of a file, so that a
file changed is loaded again; :URL for a URL), or NIL and why it cannot be
loaded."
  (cond ((http-url-p source)
         (if *markdown-remote-images*
             :url
             (values nil "remote images are off")))
        ((url-p source) (values nil "not an http(s) URL"))
        (t
         (or (ignore-errors (and (probe-file source) (file-write-date source)))
             (values nil "no such file")))))

(defun markdown-image (source &key (load t))
  "The image of SOURCE if it is loaded; otherwise :LOADING (it is being
loaded, or not yet with LOAD false: the buffers are drawn again when it is)
or (:FAILED message).  An image that failed is tried again after
*IMAGE-RETRY-SECONDS*, one of another version at once (it replaces the
old one in the cache)."
  (multiple-value-bind (version why) (image-version source)
    (unless version
      (return-from markdown-image (list :failed why)))
    (let ((state (gethash source *markdown-images*)))
      (when (and state
                 (or (not (equal version (car (last state))))
                     (and (eq (first state) :failed)
                          (> (get-universal-time) (+ (third state) *image-retry-seconds*)))))
        (remhash source *markdown-images*)
        (setf state nil))
      (case (first state)
        (:loaded (second state))
        (:loading :loading)
        (:failed (list :failed (second state)))
        (t
         (cond ((not load) :loading)
               (t
                (setf (gethash source *markdown-images*) (list :loading version))
                (stele:load-image
                 source
                 (lambda (image &optional error)
                   ;; (unless a newer version replaced it meanwhile)
                   (when (equal (gethash source *markdown-images*) (list :loading version))
                     (setf (gethash source *markdown-images*)
                           (if image
                               (list :loaded image version)
                               (list :failed error (get-universal-time) version))))
                   ;; (an event of send-event is not followed by a redisplay)
                   (refresh-markdown-buffers :force t)
                   (lem:redraw-display)))
                :loading)))))))

(defun image-display (source alt width rows &key (load t))
  "What an image shows as, (string attribute): the image of SOURCE, at most
WIDTH cells wide and ROWS high, or ALT while it is loaded (not started
with LOAD false) or if it cannot be.  The second value is the rows it takes."
  (let ((image (markdown-image source :load load))
        (alt (if (plusp (length alt)) alt "image")))
    (cond ((view:image-p image)
           (multiple-value-bind (cell-width cell-height) (stele:cell-size)
             ;; its px, at most WIDTH x ROWS (an image taller than the
             ;; window would not let the cursor pass it), as cells (fractions)
             (let* ((ratio (/ (view:image-height image) (max 1 (view:image-width image))))
                    (shown (min (view:image-width image)
                                (max 16 (* width cell-width))
                                (max 16 (/ (* rows cell-height) (max ratio 1/1000)))))
                    (height (* shown ratio))
                    (columns (rationalize (/ shown cell-width)))
                    (rows (rationalize (/ height cell-height))))
               (values (list " " (lem:make-attribute
                                  :plist (list :image image :width columns :height rows)))
                       (max 1 (ceiling rows))))))
          ((eq image :loading)
           (list (format nil "[~A]" alt) (md-attribute :missing)))
          (t
           (list (format nil "[~A: ~A]" alt (if (consp image) (second image) "cannot be shown"))
                 (md-attribute :missing))))))

;;; ---- overlays
;;;
;;; A line is decorated by a DECORATOR (see the struct).

(defun note-rows (decorator rows)
  "Note that the line takes ROWS lines of the window (a heading, an image):
keeping the cursor in the window counts them (KEEP-CURSOR-SHOWN)."
  (let ((table (or (lem:buffer-value (lem:point-buffer (decorator-point decorator)) 'markdown-rows)
                   (setf (lem:buffer-value (lem:point-buffer (decorator-point decorator)) 'markdown-rows)
                         (make-hash-table)))))
    (setf (gethash (decorator-line decorator) table)
          (max rows (gethash (decorator-line decorator) table 1)))))

(defun column-point (decorator column)
  (let ((point (lem:copy-point (decorator-point decorator) :temporary)))
    (lem:line-start point)
    (lem:character-offset point column)
    point))

(defun markdown-overlays (buffer)
  "The overlays made for BUFFER, by line: line -> overlays."
  (or (lem:buffer-value buffer 'markdown-overlays)
      (setf (lem:buffer-value buffer 'markdown-overlays) (make-hash-table))))

(defun remember-overlay (decorator overlay)
  (push overlay (gethash (decorator-line decorator)
                         (markdown-overlays (lem:point-buffer (decorator-point decorator)))))
  overlay)

(defun add-overlay (decorator start end attribute &rest properties)
  "An overlay on the columns START..END of the line, with ATTRIBUTE (an
attribute or the name of one of md-attribute) and the overlay PROPERTIES."
  (when (< start end)
    (let ((overlay (lem:make-overlay (column-point decorator start)
                                     (column-point decorator end)
                                     (cond ((keywordp attribute) (md-attribute attribute))
                                           (attribute)
                                           (t (lem:make-attribute))))))
      (loop :for (key value) :on properties :by #'cddr
            :do (lem:overlay-put overlay key value))
      (remember-overlay decorator overlay))))

(defun add-line-background (decorator attribute)
  (remember-overlay decorator (lem:make-line-overlay (decorator-point decorator)
                                                     (md-attribute attribute))))

(defun hide (decorator start end)
  "Hide the mark START..END, or dim it on the line of the cursor."
  (if (decorator-reveal decorator)
      (add-overlay decorator start end :mark)
      (add-overlay decorator start end nil :invisible t)))

(defun show-as (decorator start end display)
  "Show START..END as DISPLAY, (string attribute), or dim it on the line of
the cursor."
  (if (decorator-reveal decorator)
      (add-overlay decorator start end :mark)
      (add-overlay decorator start end nil :display display)))

(defun clear-markdown-overlays (buffer)
  (let ((overlays (markdown-overlays buffer)))
    (maphash (lambda (line list)
               (declare (ignore line))
               (mapc #'lem:delete-overlay list))
             overlays)
    (clrhash overlays)))

(defun clear-line-overlays (buffer line)
  "Delete the overlays made for LINE of BUFFER, and what was noted of it."
  (let ((overlays (markdown-overlays buffer)))
    (mapc #'lem:delete-overlay (gethash line overlays))
    (remhash line overlays))
  (let ((rows (lem:buffer-value buffer 'markdown-rows)))
    (when rows (remhash line rows))))

;;; ---- the text of a line: code, images, links, emphasis

(defun marked-p (string &optional (from 0))
  "Whether STRING has, from FROM, a character that Markdown text marks with
(code, links, images, emphasis)."
  (find-if (lambda (c) (find c "`[*_~")) string :start from))

(defun decorate-text (decorator string from)
  "Decorate the text of STRING (the line) from the column FROM."
  (unless (marked-p string from)
    (return-from decorate-text))
  (let ((taken '()))
    (flet ((free-p (start end)
             (notany (lambda (range) (and (< start (cdr range)) (< (car range) end))) taken))
           (take (start end) (push (cons start end) taken)))
      ;; code spans first: what is in them is not Markdown
      (when (find #\` string :start from)
        (ppcre:do-scans (start end rs re *code-span-scanner* string nil :start from)
          (take start end)
          (hide decorator start (aref rs 1))
          (add-overlay decorator (aref rs 1) (aref re 1) :code)
          (hide decorator (aref re 1) end)))
      ;; ![alt](image)
      (when (search "](" string :start2 from)
       (ppcre:do-scans (start end rs re *image-scanner* string
                        nil :start from)
        (when (free-p start end)
          (take start end)
          (multiple-value-bind (display height)
              (image-display (image-source (subseq string (aref rs 1) (aref re 1))
                                           (lem:point-buffer (decorator-point decorator)))
                             (subseq string (aref rs 0) (aref re 0))
                             (decorator-width decorator)
                             (decorator-rows decorator)
                             ;; (not while the target is being typed)
                             :load (not (decorator-reveal decorator)))
            (show-as decorator start end display)
            (when (and height (not (decorator-reveal decorator)))
              (note-rows decorator height))))))
      ;; [text](target): the text underlined, the target hidden
      (when (search "](" string :start2 from)
        (ppcre:do-scans (start end rs re *link-scanner* string nil :start from)
          (when (free-p start end)
            (take start end)
            (hide decorator start (aref rs 0))
            (add-overlay decorator (aref rs 0) (aref re 0) :link)
            (hide decorator (aref re 0) end))))
      ;; **bold**, ~~struck~~, *italic*
      (loop :for (regex attribute marks) :in *emphasis*
            :when (find-if (lambda (c) (find c marks)) string :start from)
            :do (ppcre:do-scans (start end rs re regex string nil :start from)
                 (when (free-p start end)
                   (let* ((text (1- (length rs)))
                          (open (aref rs text))
                          (close (aref re text)))
                     (hide decorator start open)
                     (add-overlay decorator open close attribute)
                     (hide decorator close end))))))))

;;; ---- the blocks: headings, rules, quotes, lists, tables

(defun decorate-line (decorator string)
  "Decorate the line STRING (not in a code block)."
  (let ((length (length string)))
    (cond
      ;; # heading
      ((ppcre:scan *heading-scanner* string)
       (let* ((level (position #\# string :test-not #'char=))
              (text (or (position-if-not (lambda (c) (member c '(#\Space #\Tab))) string :start level)
                        length)))
         (add-overlay decorator 0 length (nth (1- level) *heading-attributes*))
         (note-rows decorator (ceiling (or (view:attribute-scale
                                            (md-attribute (nth (1- level) *heading-attributes*)))
                                           1)))
         (if (decorator-folded decorator)
             ;; a folded section: a chevron in place of the marks
             (show-as decorator 0 text (list *fold-mark* (md-attribute :bullet)))
             (hide decorator 0 text))
         (decorate-text decorator string text)))
      ;; --- a rule
      ((ppcre:scan *rule-scanner* string)
       (let ((columns (max 3 (decorator-width decorator))))
         (show-as decorator 0 length
                  (list (make-string columns :initial-element #\─) (md-attribute :rule)))))
      ;; > quote
      ((ppcre:scan *quote-scanner* string)
       (let ((text (nth-value 1 (ppcre:scan *quote-mark-scanner* string))))
         (show-as decorator 0 text (list "▎ " (md-attribute :quote-bar)))
         (add-overlay decorator text length :quote)
         (decorate-text decorator string text)))
      ;; - item, 1. item, - [ ] task
      ((ppcre:scan *item-scanner* string)
       (multiple-value-bind (start text rs re)
           (ppcre:scan *item-parts-scanner* string)
         (declare (ignore start))
         (let ((level (floor (aref re 0) 2))
               (marker (char string (aref rs 1))))
           (cond ((aref rs 3)
                  ;; a task: its box in place of the bullet
                  (let ((done (char-equal (char string (aref rs 4)) #\x)))
                    (hide decorator (aref rs 1) (aref rs 3))
                    ;; (with a space: the box is wider than its cell)
                    (show-as decorator (aref rs 3) (1- (aref re 3))
                             (list (if done "☑ " "☐ ") (md-attribute :bullet)))
                    (when done (add-overlay decorator text length :done))))
                 ((digit-char-p marker)
                  (add-overlay decorator (aref rs 1) (aref re 1) :bullet))
                 (t
                  (let* ((bullet (nth (mod level (length *bullets*)) *bullets*))
                         ;; a bullet of two cells covers a space after the marker
                         (end (if (< 1 (lem:string-width bullet))
                                  (min (aref re 2) (1+ (aref re 1)))
                                  (aref re 1))))
                    (show-as decorator (aref rs 1) end
                             (list bullet (md-attribute :bullet))))))
           (decorate-text decorator string text))))
      ;; | a | table |
      ((ppcre:scan *pipe-row-scanner* string)
       (if (ppcre:scan *pipe-delimiter-scanner* string)
           (add-overlay decorator 0 length :table)
           (progn
             (ppcre:do-matches (start end *pipe-scanner* string)
               (add-overlay decorator start end :table))
             (decorate-text decorator string 0))))
      (t (decorate-text decorator string 0)))))

;;; ---- tables
;;;
;;; The rows of a table are drawn in columns: the cells padded to the width
;;; of their column (as they read: the hidden marks are not counted), the |
;;; as lines (│) and the row under the header as ├──┼──┤.  The text stays
;;; as it is: the | show the padding before and after them, and the spaces
;;; around the text of a cell are hidden.  The row of the cursor shows its
;;; marks, in the columns too.  See the struct TABLE-LAYOUT.

(defun table-row-p (string)
  "Whether STRING begins with | (after at most three spaces)."
  (let ((start (position #\Space string :test-not #'char=)))
    (and start (<= start 3) (char= (char string start) #\|))))

(defun table-delimiter-p (string)
  (ppcre:scan *table-delimiter-scanner* string))

(defun table-pipes (string)
  "The columns of the | of the row STRING (not those after a \\)."
  (loop :for i :from 0 :below (length string)
        :when (and (char= (char string i) #\|)
                  (or (zerop i) (char/= (char string (1- i)) #\\)))
          :collect i))

(defun table-cells (string)
  "The cells of the row STRING, (start . end) between its |, and after the
last one if something is there."
  (let ((pipes (table-pipes string)))
    (append (loop :for (start end) :on pipes
                  :while end
                  :collect (cons (1+ start) end))
            (let ((last (car (last pipes))))
              (when (and last (string/= "" (string-trim " " (subseq string (1+ last)))))
                (list (cons (1+ last) (length string))))))))

(defun cell-text (string cell)
  "The text of CELL of STRING, without the spaces around it: (start . end)."
  (let* ((start (or (position #\Space string :start (car cell) :end (cdr cell) :test-not #'char=)
                    (cdr cell)))
         (end (if (= start (cdr cell))
                  start
                  (1+ (position #\Space string :start start :end (cdr cell) :test-not #'char= :from-end t)))))
    (cons start end)))

(defun rendered-width (text)
  "How wide TEXT (a cell) is as it reads: the marks of code, links and
emphasis hidden."
  (unless (marked-p text)
    (return-from rendered-width (lem:string-width text)))
  (let ((text (ppcre:regex-replace-all *code-span-scanner* text "\\2")))
    (setf text (ppcre:regex-replace-all *link-or-image-scanner* text "\\1"))
    (loop :for (regex nil marks) :in *emphasis*
          :when (find-if (lambda (c) (find c marks)) text)
            :do (setf text (ppcre:regex-replace-all regex text
                                                 (lambda (match &rest groups)
                                                   (declare (ignore match))
                                                   (car (last groups)))
                                                 :simple-calls t)))
    (lem:string-width text)))

(defun table-aligns (string)
  (mapcar (lambda (cell)
            (let* ((text (cell-text string cell))
                   (spec (subseq string (car text) (cdr text)))
                   (left (and (plusp (length spec)) (char= (char spec 0) #\:)))
                   (right (and (plusp (length spec)) (char= (char spec (1- (length spec))) #\:))))
              (cond ((and left right) :center)
                    (right :right)
                    (t :left))))
          (table-cells string)))

(defun cell-width (string cell reveal)
  "How wide CELL of the row STRING is drawn, with a space on each side: as
it is on the line of the cursor (REVEAL), as it reads elsewhere."
  (if reveal
      (lem:string-width (subseq string (car cell) (cdr cell)))
      (let ((text (cell-text string cell)))
        (+ 2 (rendered-width (subseq string (car text) (cdr text)))))))

(defun table-layout (point cursor)
  "The layout of the table whose first row is the line of POINT (CURSOR:
the line of the cursor): its lines, and the widths and the alignment of its
columns if it is a table (a header, then a row of ---)."
  (let ((first (lem:line-number-at-point point))
        (rows '()))
    (lem:with-point ((p point))
      (loop :for line :from first
            :for string := (lem:line-string p)
            :while (table-row-p string)
            :do (push (cons line string) rows)
            :while (lem:line-offset p 1)))
    (setf rows (nreverse rows))
    (let ((layout (make-table-layout :first-line first :last-line (car (car (last rows))))))
      (when (and (second rows) (table-delimiter-p (cdr (second rows))))
        (let ((widths '()))
          (loop :for (line . string) :in rows
                :for i :from 0
                :unless (and (= i 1) (not (eql line cursor)))   ; (the --- row, unless it shows its marks)
                  :do (setf (gethash line (table-layout-cells layout))
                           (mapcar (lambda (cell) (cell-width string cell (eql line cursor)))
                                   (table-cells string)))
                     (loop :for width :in (gethash line (table-layout-cells layout))
                           :for k :from 0
                           :do (if (< k (length widths))
                                  (setf (nth k widths) (max width (nth k widths)))
                                  (setf widths (append widths (list (max 3 width)))))))
          (setf (table-layout-widths layout) widths
                (table-layout-aligns layout) (table-aligns (cdr (second rows))))))
      layout)))

(defun pad (n)
  (make-string (max 0 n) :initial-element #\Space))

(defun decorate-table-row (decorator string layout)
  "Decorate the row STRING of the table of LAYOUT in its columns."
  (let ((widths (table-layout-widths layout))
        (reveal (decorator-reveal decorator))
        (line (decorator-line decorator)))
    (cond
      ;; |---|---|: ├───┼───┤
      ((and (= line (1+ (table-layout-first-line layout))) (not reveal))
       (show-as decorator (or (position #\| string) 0) (length string)
                (list (format nil "├~{~A~^┼~}┤"
                              (mapcar (lambda (width) (make-string width :initial-element #\─)) widths))
                      (md-attribute :table))))
      (t
       ;; each cell: what comes before its text (after the | before it) and
       ;; after it (before the | after it)
       (let* ((cells (table-cells string))
              (known (gethash line (table-layout-cells layout)))
              (around
                (loop :for cell :in cells
                      :for k :from 0
                      :for drawn := (or (nth k known) (cell-width string cell reveal))
                      :for width := (or (nth k widths) 0)
                      :for align := (or (nth k (table-layout-aligns layout)) :left)
                      :collect (if reveal
                                  (cons "" (pad (- width drawn)))
                                  (let* ((extra (- width drawn))
                                         (left (case align (:right extra) (:center (floor extra 2)) (t 0))))
                                    (cons (concatenate 'string " " (pad left))
                                          (concatenate 'string (pad (- extra left)) " "))))))
              (bar (if reveal "|" "│")))
         (loop :for pipe :in (table-pipes string)
               :for k :from 0
               :do (add-overlay decorator pipe (1+ pipe) nil
                               :display (list (concatenate 'string
                                                           (if (plusp k) (cdr (nth (1- k) around)) "")
                                                           bar
                                                           (or (car (nth k around)) ""))
                                              (md-attribute :table))))
         (unless reveal
           (dolist (cell cells)
             (let ((text (cell-text string cell)))
               (add-overlay decorator (car cell) (car text) nil :invisible t)
               (add-overlay decorator (cdr text) (cdr cell) nil :invisible t))))
         ;; the header in bold
         (when (= line (table-layout-first-line layout))
           (dolist (cell cells)
             (let ((text (cell-text string cell)))
               (add-overlay decorator (car text) (cdr text) :bold))))
         (decorate-text decorator string 0))))))

;;; ---- the buffer

(defun fence-p (string)
  "The fence that STRING begins with: three or more ` or ~ (all of them,
\"````\" for four), or NIL."
  (let ((start (position #\Space string :test-not #'char=)))
    (when (and start (<= start 3) (member (char string start) '(#\` #\~)))
      (let* ((mark (char string start))
             (end (or (position mark string :start start :test-not #'char=) (length string))))
        (when (<= 3 (- end start))
          (subseq string start end))))))

(defun fence-line (fence string)
  "The fence of STRING if it opens a code block (FENCE NIL) or closes the
one that FENCE opened (the same mark, at least as many, nothing after them),
or NIL: a ``` in a block of ```` is a line of the block."
  (let ((this (fence-p string)))
    (cond ((null this) nil)
          ((null fence) this)
          ((and (char= (char this 0) (char fence 0))
                (<= (length fence) (length this))
                (string= "" (string-trim " " (subseq string (+ (search this string) (length this))))))
           this))))

(defun buffer-windows (buffer)
  (remove buffer (lem:window-list) :key #'lem:window-buffer :test-not #'eq))

(defun shown-lines (buffer)
  "For each window of BUFFER, (first-line lines): the first line of the
buffer it shows (with a margin above), and how many lines it can show (with
a margin below; the lines of folds are not counted)."
  (mapcar (lambda (window)
            (list (max 1 (- (lem:line-number-at-point (lem:window-view-point window)) 2))
                  (+ (lem:window-height window) 4)))
          (buffer-windows buffer)))

(defun cursor-line (buffer)
  "The line of the cursor in BUFFER, if it is the buffer of the current window."
  (when (eq buffer (lem:window-buffer (lem:current-window)))
    (lem:line-number-at-point (lem:buffer-point buffer))))

(defun hidden-line-p (point)
  "Whether the line of POINT is hidden in a fold."
  (and (not (lem:first-line-p point)) (fold-hiding point) t))

(defun folded-lines (buffer)
  "The lines of BUFFER that begin a fold."
  (loop :for overlay :in (lem:buffer-overlays buffer)
        :when (lem:overlay-get overlay :fold)
          :collect (lem:line-number-at-point (lem:overlay-start overlay))))

(defun decorate-diff-line (decorator string)
  "Colour a line of a diff: added, removed, a hunk."
  (let ((attribute (and (plusp (length string))
                        (case (char string 0)
                          (#\+ (unless (eql 0 (search "+++" string)) :added))
                          (#\- (unless (eql 0 (search "---" string)) :removed))
                          (#\@ :hunk)))))
    (when attribute
      (add-overlay decorator 0 (length string) attribute))))

(defun fold-hiding (point)
  "The invisible overlay (a fold) that hides the line of POINT, or NIL."
  (lem:with-point ((p point))
    (lem:line-start p)
    (when (lem:character-offset p -1)
      (find-if (lambda (overlay)
                 (and (lem:overlay-get overlay :fold)
                      (lem:overlay-get overlay :invisible)
                      (lem:point<= (lem:overlay-start overlay) p)
                      (lem:point< p (lem:overlay-end overlay))))
               (lem:buffer-overlays (lem:point-buffer point))))))

;;; What a line is in depends on the lines before it (a code block, a
;;; table): it is kept for each line, (fence language table) — the fence
;;; and the language of the code block the line is in or after the fence
;;; of, and the first line of the table it is a row of — and made again
;;; from the first line that changed, up to the lines that are shown.

(defun line-contexts (buffer)
  "The contexts of the first lines of BUFFER that are known: a vector, the
first line at 0."
  (or (lem:buffer-value buffer 'markdown-contexts)
      (setf (lem:buffer-value buffer 'markdown-contexts)
            (make-array 256 :adjustable t :fill-pointer 0))))

(defun forget-line-contexts (start end old-length)
  "After a change of a buffer in markdown-live-mode from START: the contexts
from its line are not known, and the first line that changed is noted
\(after-change-functions)."
  (declare (ignore end old-length))
  (let* ((buffer (lem:point-buffer start))
         (contexts (lem:buffer-value buffer 'markdown-contexts))
         (line (and (lem:mode-active-p buffer 'markdown-live-mode)
                    (lem:line-number-at-point start))))
    (when (and line contexts)
      (setf (fill-pointer contexts) (min (fill-pointer contexts) (1- line))))
    (when line
      (let ((changed (lem:buffer-value buffer 'markdown-changed)))
        (setf (lem:buffer-value buffer 'markdown-changed) (if changed (min changed line) line))))))

(defun line-context (point line)
  "The context of LINE, the line of POINT: (fence language table)."
  (let* ((contexts (line-contexts (lem:point-buffer point)))
         (known (fill-pointer contexts)))
    (when (< known line)
      ;; from the last line known, made again (what is after it is not kept)
      (let ((from (max 1 known))
            (fence nil) (language nil) (table nil))
        (when (plusp known)
          (destructuring-bind (f l tb) (aref contexts (1- known))
            (declare (ignore tb))
            (setf fence f language l))
          (when (<= 2 known)
            (setf table (third (aref contexts (- known 2)))))
          (setf (fill-pointer contexts) (1- known)))
        (lem:with-point ((p point))
          (lem:move-to-line p from)
          (loop :for n :from from :to line
                :do (let* ((string (lem:line-string p))
                          (this (fence-line fence string)))
                     (setf table (and (null fence) (null this) (table-row-p string)
                                      (or table n)))
                     (vector-push-extend (list fence language table) contexts)
                     (when this
                       (setf language (and (null fence)
                                           (string-trim " `~" (subseq string (+ (search this string)
                                                                                (length this)))))
                             fence (if fence nil this))))
                :while (lem:line-offset p 1)))))
    (aref contexts (1- line))))

(defun decorate-buffer-line (point line cursor folded width rows tables)
  "Make the overlays of LINE, the line of POINT (CURSOR: the line of the
cursor; FOLDED: the lines that begin a fold; WIDTH and ROWS: see the struct
DECORATOR; TABLES: the layouts of the tables, by first line)."
  (destructuring-bind (fence language table) (line-context point line)
    (let* ((string (lem:line-string point))
           (decorator (make-decorator :point point :line line
                                      :reveal (eql line cursor) :width width :rows rows
                                      :folded (member line folded)))
           (this-fence (fence-line fence string)))
      (cond
        ;; ``` lang: the language small, the marks hidden
        (this-fence
         (add-line-background decorator :code-block)
         (let ((marks (+ (search this-fence string) (length this-fence))))
           (if (decorator-folded decorator)
               (show-as decorator 0 marks (list *fold-mark* (md-attribute :bullet)))
               (hide decorator 0 marks))
           (add-overlay decorator marks (length string) :fence)))
        (fence
         (add-line-background decorator :code-block)
         (when (equal language "diff")
           (decorate-diff-line decorator string)))
        (table
         (let ((layout (or (gethash table tables)
                           (setf (gethash table tables)
                                 (lem:with-point ((p point))
                                   (lem:line-offset p (- table line))
                                   (table-layout p cursor))))))
           (if (table-layout-widths layout)
               (decorate-table-row decorator string layout)
               (decorate-line decorator string))))
        (t
         (decorate-line decorator string))))))

(defun decorated-lines (buffer)
  "The lines of BUFFER that have their overlays: line -> T."
  (or (lem:buffer-value buffer 'markdown-decorated)
      (setf (lem:buffer-value buffer 'markdown-decorated) (make-hash-table))))

(defun forget-line (buffer line)
  "LINE of BUFFER is to be decorated again."
  (clear-line-overlays buffer line)
  (remhash line (decorated-lines buffer)))

(defun forget-table-of (buffer line)
  "If LINE of BUFFER is a row of a table, all its rows are to be decorated
again (the widths of its columns depend on each)."
  (let* ((contexts (lem:buffer-value buffer 'markdown-contexts))
         (start (and contexts (<= 1 line (fill-pointer contexts))
                     (third (aref contexts (1- line))))))
    (when start
      (loop :for n :from start :to (fill-pointer contexts)
            :while (eql start (third (aref contexts (1- n))))
            :do (forget-line buffer n)))))

(defun forget-lines-from (buffer from)
  "The lines of BUFFER from FROM (where the text changed: the lines after
it may be others now) are to be decorated again."
  (when (< 1 from) (forget-table-of buffer (1- from)))
  (dolist (line (loop :for line :being :the :hash-keys :of (markdown-overlays buffer)
                      :when (<= from line) :collect line))
    (clear-line-overlays buffer line))
  (let ((done (decorated-lines buffer)))
    (dolist (line (loop :for line :being :the :hash-keys :of done
                        :when (<= from line) :collect line))
      (remhash line done)))
  (let ((rows (lem:buffer-value buffer 'markdown-rows)))
    (when rows
      (dolist (line (loop :for line :being :the :hash-keys :of rows
                          :when (<= from line) :collect line))
        (remhash line rows)))))

(defun decorate-buffer (buffer)
  "Make the overlays of the lines of BUFFER that windows show and do not
have them: from the first line of each window (with a margin above), as
many lines as it shows (with a margin below), the folds passed over at
once.  The overlays of the lines no longer shown are deleted."
  (let ((cursor (cursor-line buffer))
        (folded (folded-lines buffer))
        (tables (make-hash-table))
        (done (decorated-lines buffer))
        (shown (make-hash-table)))
    (dolist (window (buffer-windows buffer))
      ;; the overlays are the buffer's: rules and images are made for the
      ;; narrowest and lowest window that shows it
      (let ((width (max 10 (- (reduce #'min (buffer-windows buffer) :key #'text-columns) 2)))
            (rows (max 3 (- (reduce #'min (buffer-windows buffer) :key #'shown-rows) 2)))
            (lines (+ (lem:window-height window) 4))
            (count 0))
        (lem:with-point ((point (lem:window-view-point window)))
          (lem:line-start point)
          (loop :repeat 2 :while (lem:line-offset point -1))
          (loop
            (let ((line (lem:line-number-at-point point))
                  (fold (and (not (lem:first-line-p point)) (fold-hiding point))))
              (cond (fold
                     ;; (its last line: the next one is after it)
                     (lem:move-point point (lem:overlay-end fold)))
                    (t
                     (incf count)
                     (setf (gethash line shown) t)
                     (unless (gethash line done)
                       (setf (gethash line done) t)
                       (decorate-buffer-line point line cursor folded width rows tables)))))
            (unless (and (< count lines) (lem:line-offset point 1))
              (return))))))
    (dolist (line (loop :for line :being :the :hash-keys :of done
                        :unless (gethash line shown) :collect line))
      (forget-line buffer line))))

(defun redecorate-buffer (buffer)
  "Delete all the overlays of BUFFER and make those of the lines shown."
  (clear-markdown-overlays buffer)
  (clrhash (decorated-lines buffer))
  (setf (lem:buffer-value buffer 'markdown-rows) nil)
  (decorate-buffer buffer))

;;; ---- folding

(defun heading-level (string)
  "The level of the heading STRING (1 for #), or NIL."
  (when (ppcre:scan *heading-scanner* string)
    (position #\# string :test-not #'char=)))

(defun section-end (point level)
  "The point where the section of the heading of LEVEL at POINT ends: the
start of the next heading of LEVEL or higher (headings in code blocks are
not headings), or the end of the buffer.  With LEVEL 6, the next heading."
  (let ((end (lem:copy-point point :temporary))
        (fence nil))
    (loop
      (unless (lem:line-offset end 1)
        (lem:buffer-end end)
        (return end))
      (let* ((string (lem:line-string end))
             (this-fence (fence-line fence string)))
        (cond (this-fence
               (setf fence (if fence nil this-fence)))
              ((and (null fence)
                    (let ((other (heading-level string)))
                      (and other (<= other level))))
               (return end)))))))

(defun fence-end (point fence)
  "The start of the line after the code block that the fence at POINT opens."
  (let ((end (lem:copy-point point :temporary)))
    (loop
      (unless (lem:line-offset end 1)
        (lem:buffer-end end)
        (return end))
      (when (fence-line fence (lem:line-string end))
        (unless (lem:line-offset end 1) (lem:line-end end))
        (return end)))))

(defun in-code-block-p (point)
  "Whether the line of POINT is in a code block (after an odd number of fences)."
  (let ((fence nil))
    (lem:with-point ((p (lem:buffer-start-point (lem:point-buffer point))))
      (loop :until (lem:same-line-p p point)
            :do (let ((this (fence-line fence (lem:line-string p))))
                 (when this
                   (setf fence (if fence nil this))))
               (unless (lem:line-offset p 1) (return))))
    fence))

(defun markdown-fold-region (point &key (level nil))
  "The region that folds at the line of POINT, (values start end), or NIL:
the section of a heading (with LEVEL, up to the next heading of LEVEL or
higher), or a code block from its opening fence."
  (let* ((start (lem:copy-point point :temporary))
         (string (lem:line-string start)))
    (lem:line-start start)
    (let ((end (unless (in-code-block-p start)
                 (let ((heading (heading-level string))
                       (fence (fence-p string)))
                   (cond (heading (section-end start (or level heading)))
                         (fence (fence-end start fence)))))))
      ;; (not the blank lines before the next heading: they stay)
      (when end
        (lem:with-point ((last end))
          (loop :while (and (lem:line-offset last -1)
                           (lem:point< start last)
                           (string= "" (string-trim " " (lem:line-string last))))
                :do (lem:move-point end last))))
      (when (and end (not (lem:same-line-p start end)))
        (values start end)))))

(defun fold-at (point &key level)
  "Fold the region at the line of POINT; the fold, or NIL."
  (multiple-value-bind (start end) (markdown-fold-region point :level level)
    (when start
      (lem:place-region-placeholder-overlay start end :placeholder " ⋯"))))

(defun fold-header-p (point)
  (some (lambda (overlay)
          (and (lem:overlay-get overlay :fold)
               (lem:same-line-p (lem:overlay-start overlay) point)))
        (lem:buffer-overlays (lem:point-buffer point))))

(defun unfold-buffer (buffer)
  (dolist (overlay (copy-list (lem:buffer-overlays buffer)))
    (when (lem:overlay-get overlay :fold)
      (lem:delete-overlay overlay))))

(lem:define-command markdown-fold-or-indent () ()
  "On a heading or a code block, fold or unfold it; elsewhere, indent."
  (let ((point (lem:current-point)))
    (cond ((fold-header-p point)
           (lem/language-mode:fold-toggle-at-point point))
          ((markdown-fold-region point)
           (fold-at point)
           (lem:line-start point))
          (t (lem:call-command (lem:find-command "indent-line-and-complete-symbol") nil)))))

(defun fold-headings (buffer function)
  "Fold at each heading of BUFFER (not in code blocks) for which FUNCTION of
its level returns true, or a level to fold its section to."
  (let ((fence nil))
    (lem:with-point ((point (lem:buffer-start-point buffer)))
      (loop
        (let* ((string (lem:line-string point))
               (this-fence (fence-line fence string))
               (level (and (null fence) (heading-level string))))
          (cond (this-fence
                 (setf fence (if fence nil this-fence)))
                ((and level (not (hidden-line-p point)))
                 (let ((fold (funcall function level)))
                   (when fold
                     (fold-at point :level (if (integerp fold) fold level)))))))
        (unless (lem:line-offset point 1) (return))))))

(lem:define-command markdown-cycle-folds () ()
  "Show the outline of the buffer (its first headings), then all its
headings, then all of it."
  (let* ((buffer (lem:current-buffer))
         (state (lem:buffer-value buffer 'markdown-fold-cycle))
         (top (let ((levels '()))
                (fold-headings buffer (lambda (level) (push level levels) nil))
                (and levels (reduce #'min levels)))))
    (unfold-buffer buffer)
    (setf (lem:buffer-value buffer 'markdown-fold-cycle)
          (case state
            ((nil :all)
             ;; the outline: the sections of the first headings folded
             (fold-headings buffer (lambda (level) (= level top)))
             (lem:message "Outline")
             :outline)
            (:outline
             ;; the headings: what is under each, up to the next one
             (fold-headings buffer (lambda (level) (declare (ignore level)) 6))
             (lem:message "Headings")
             :headings)
            (t
             (lem:message "All")
             :all)))
    (let ((point (lem:current-point)))
      (when (hidden-line-p point)
        (loop :while (and (hidden-line-p point) (lem:line-offset point -1))))
      (lem:line-start point))))

;;; ---- the mode

(defun markdown-live-on ()
  (setf (lem:buffer-value (lem:current-buffer) 'markdown-state) nil
        (lem:buffer-value (lem:current-buffer) 'markdown-contexts) nil
        (lem:buffer-value (lem:current-buffer) 'markdown-decorated) nil
        (lem:variable-value 'lem/language-mode:fold-region-function :buffer (lem:current-buffer))
        'markdown-fold-region)
  (refresh-markdown-buffers :force t))

(defun markdown-live-off ()
  (let ((buffer (lem:current-buffer)))
    (clear-markdown-overlays buffer)
    (setf (lem:buffer-value buffer 'markdown-state) nil
          (lem:buffer-value buffer 'markdown-decorated) nil)))

(defun markdown-state (buffer)
  "What the overlays of BUFFER depend on: its text, the line of the cursor,
the lines and the width its windows show, the theme."
  (list (lem:buffer-modified-tick buffer)
        (cursor-line buffer)
        (shown-lines buffer)
        (folded-lines buffer)
        (mapcar #'text-columns (buffer-windows buffer))
        (mapcar #'shown-rows (buffer-windows buffer))
        (multiple-value-list (stele:cell-size))
        (theme-key)))

;;; Lem counts the lines of a window as the lines of the buffer (and their
;;; wrapping, from their text): here headings and images take more lines,
;;; and the marks hidden take none.  So the view is placed here, with the
;;; lines the lines take: to keep the cursor in the window and to put it in
;;; the middle (C-l).

(defun char-widths (buffer point)
  "The columns that each character of the line of POINT takes when drawn
\(about), a vector: 0 for a mark its overlays hide, what they show instead
for the first character of what they replace, and text of other sizes at
its size."
  (let* ((string (lem:line-string point))
         (length (length string))
         (scales (make-array length :initial-element 1))
         (shown (make-array length :initial-element t))
         (replaced (make-array length :initial-element nil)))
    (dolist (overlay (gethash (lem:line-number-at-point point) (markdown-overlays buffer)))
      (let ((start (min length (lem:point-charpos (lem:overlay-start overlay))))
            (end (if (lem:same-line-p (lem:overlay-end overlay) point)
                     (min length (lem:point-charpos (lem:overlay-end overlay)))
                     length))
            (display (lem:overlay-get overlay :display))
            (scale (view:attribute-scale (lem:overlay-attribute overlay))))
        (cond ((or (lem:overlay-get overlay :invisible) display)
               (fill shown nil :start start :end end)
               (when (and (consp display) (stringp (first display)) (< start end))
                 (setf (aref replaced start) (lem:string-width (first display)))))
              (scale
               (loop :for i :from start :below end
                     :do (setf (aref scales i) (* scale (aref scales i))))))))
    (let ((widths (make-array length)))
      (dotimes (i length widths)
        (setf (aref widths i)
              (+ (or (aref replaced i) 0)
                 (if (aref shown i)
                     (* (aref scales i) (lem:string-width (string (char string i))))
                     0)))))))

(defun line-display-width (buffer point)
  "The columns that the line of POINT takes when drawn (about): see CHAR-WIDTHS."
  (reduce #'+ (char-widths buffer point)))

(defun noted-rows (buffer point)
  "The rows that each wrapped piece of the line of POINT takes: those of its
heading or image, or 1."
  (let ((table (lem:buffer-value buffer 'markdown-rows)))
    (or (and table (gethash (lem:line-number-at-point point) table)) 1)))

(defun wrapped-rows (width columns)
  "The pieces that a line WIDTH columns wide wraps to in a window COLUMNS wide."
  (max 1 (ceiling width (max 1 (1- columns)))))

(defun line-rows (buffer point columns)
  "The lines of the window that the line of POINT takes (about, when it is
not decorated: as many as it wraps to)."
  (if (and (not (lem:first-line-p point)) (hidden-line-p point))
      0
      (* (wrapped-rows (line-display-width buffer point) columns)
         (noted-rows buffer point))))

(defun text-columns (window)
  "The cells of a row of WINDOW that its text takes (without the left
margin, such as line numbers): Lem wraps a line one cell before."
  (max 2 (- (lem:window-width window) (lem:window-left-width window))))

(defun shown-rows (window)
  "The lines of WINDOW that show its buffer."
  (max 1 (- (lem:window-height window)
            (if (lem:window-use-modeline-p window) 1 0))))

(defun rows-through (buffer from to columns limit)
  "The lines of the window that the lines of FROM to TO take (counted up to
a little more than LIMIT)."
  (lem:with-point ((p from))
    (lem:line-start p)
    (loop :with total := 0
          :do (incf total (line-rows buffer p columns))
          :until (or (lem:same-line-p p to) (> total limit) (not (lem:line-offset p 1)))
          :finally (return total))))

(defun show-line-at-row (window row)
  "Scroll WINDOW so that the line of its cursor begins ROW lines under its
top (or as low as it can, near the start of the buffer)."
  (let ((buffer (lem:window-buffer window))
        (columns (text-columns window)))
    (lem:with-point ((p (lem:window-point window))
                     (top (lem:window-point window)))
      (lem:line-start p)
      (lem:line-start top)
      (loop :with above := 0
            :while (lem:line-offset p -1)
            :do (let ((rows (line-rows buffer p columns)))
                  (when (> (+ above rows) row)
                    (return))
                  (incf above rows)
                  ;; (not into a fold)
                  (when (plusp rows)
                    (lem:move-point top p))))
      (lem:move-point (lem:window-view-point window) top))))

(defun keep-cursor-shown (window)
  "Move the view of WINDOW down until the line of its cursor is in it; true
if it moved."
  (let* ((buffer (lem:window-buffer window))
         (view (lem:window-view-point window))
         (cursor (lem:window-point window))
         (height (shown-rows window))
         (columns (text-columns window)))
    (when (and (lem:point<= view cursor)
               (not (lem:same-line-p view cursor))
               (> (rows-through buffer view cursor columns height) height))
      (show-line-at-row window (max 0 (- height (line-rows buffer cursor columns))))
      t)))

(defun pull-cursor-into-view (window)
  "After WINDOW scrolled, move its cursor up to the last line it shows (Lem
counts a taller row as one and may leave the cursor under the window);
true if it moved."
  (let* ((buffer (lem:window-buffer window))
         (view (lem:window-view-point window))
         (cursor (lem:window-point window))
         (height (shown-rows window))
         (columns (text-columns window)))
    (when (and (lem:point<= view cursor)
               (not (lem:same-line-p view cursor))
               (> (rows-through buffer view cursor columns height) height))
      (lem:with-point ((p view)
                       (last view))
        (lem:line-start p)
        (lem:line-start last)
        (loop :with total := 0
              :for rows := (line-rows buffer p columns)
              :do (incf total rows)
                  (when (> total height)
                    (return))
                  (when (plusp rows)
                    (lem:move-point last p))
                  (unless (lem:line-offset p 1)
                    (return)))
        (lem:move-point cursor last))
      t)))

(defun cursor-wrap-rows (window)
  "The lines of WINDOW that the line of its cursor takes before the cursor."
  (let ((point (lem:window-point window)))
    (floor (lem:string-width (subseq (lem:line-string point) 0 (lem:point-charpos point)))
           (max 1 (1- (text-columns window))))))

(defun recenter-markdown (window)
  "Scroll WINDOW so that its cursor is in the middle of what it shows: the
lines newly shown are decorated (a heading takes more lines), then counted
again."
  (let ((buffer (lem:window-buffer window)))
    (loop :repeat 4
          :for before := (lem:position-at-point (lem:window-view-point window))
          :do (show-line-at-row window (max 0 (- (floor (shown-rows window) 2)
                                                 (cursor-wrap-rows window))))
              (decorate-buffer buffer)
          :until (= before (lem:position-at-point (lem:window-view-point window))))))

(lem:define-command markdown-recenter () ()
  "Scroll so that the cursor is in the middle of the window, counting the
lines that headings, images and wrapped lines take."
  (lem:clear-screens-of-window-list)
  (recenter-markdown (lem:current-window))
  (lem:redraw-display))

(defun update-decoration (buffer old state force)
  "Make the overlays of BUFFER for STATE, after OLD: only those of the lines
that changed (from the first line whose text changed, where the cursor was
and is) and of the lines newly shown, unless what all the lines depend on
changed (the folds, the widths of the windows, the theme)."
  (let ((changed (lem:buffer-value buffer 'markdown-changed)))
    (setf (lem:buffer-value buffer 'markdown-changed) nil)
    (cond ((or force (null old)
               (not (equal (nthcdr 3 old) (nthcdr 3 state))))
           (redecorate-buffer buffer))
          (t
           (unless (eql (first old) (first state))
             (forget-lines-from buffer (or changed 1)))
           (unless (eql (second old) (second state))
             (dolist (line (list (second old) (second state)))
               (when line
                 (forget-table-of buffer line)
                 (forget-line buffer line))))
           (decorate-buffer buffer)))))

(defun refresh-markdown-buffers (&key force (keep-cursor t))
  "Decorate again the shown buffers in markdown-live-mode whose state changed
(all of their lines with FORCE), and keep the cursor of each of their
windows in it (with KEEP-CURSOR)."
  (dolist (buffer (remove-duplicates (mapcar #'lem:window-buffer (lem:window-list))))
    (when (lem:mode-active-p buffer 'markdown-live-mode)
      (let ((state (markdown-state buffer))
            (old (lem:buffer-value buffer 'markdown-state)))
        (when (or force (not (equal state old)))
          (setf (lem:buffer-value buffer 'markdown-state) state)
          (update-decoration buffer old state force)
          (when keep-cursor
            (let* ((scrolled (lem:buffer-value buffer 'markdown-scrolled))
                   (moved (remove-if-not (lambda (window)
                                           ;; after a scroll, the cursor
                                           ;; moves, not the view
                                           (if (member window scrolled)
                                               (pull-cursor-into-view window)
                                               (keep-cursor-shown window)))
                                         (buffer-windows buffer))))
              (setf (lem:buffer-value buffer 'markdown-scrolled) nil)
              (when moved
                ;; the lines now shown (and the cursor's) are decorated,
                ;; and counted again
                (let ((now (markdown-state buffer)))
                  (update-decoration buffer state now nil)
                  (mapc #'keep-cursor-shown moved)
                  (setf (lem:buffer-value buffer 'markdown-state) (markdown-state buffer)))))))))))

(defun refresh-markdown-after-command ()
  (refresh-markdown-buffers))

(defun refresh-markdown-after-scroll (window)
  "WINDOW scrolled: the lines it shows now are decorated.  Its view is not
moved back to the cursor: the command that scrolls moves the cursor after,
by Lem's count, and the refresh after the command moves it into the view."
  (let ((buffer (lem:window-buffer window)))
    (when (lem:mode-active-p buffer 'markdown-live-mode)
      (pushnew window (lem:buffer-value buffer 'markdown-scrolled))))
  (refresh-markdown-buffers :keep-cursor nil))

(defun refresh-markdown-after-show (window)
  "A window shows a buffer it did not (a file just opened): its lines are
decorated before it is drawn."
  (declare (ignore window))
  (refresh-markdown-buffers))

(defun refresh-markdown-after-resize (window)
  "A window was resized (the screen, a split): the lines it shows now are
decorated before the screen is drawn, not after the next command."
  (declare (ignore window))
  (refresh-markdown-buffers))

;;; Markdown buffers turn it on, when Lem is drawn by this frontend (the
;;; others draw no larger text).

(defun turn-on-markdown-live ()
  (when (and *markdown-live-by-default*
             (typep (lem:implementation) 'stele:stele))
    (markdown-live-mode t)))

;;; ---- editing

(lem:define-command markdown-toggle-task () ()
  "Check or uncheck the task (- [ ] ...) of the line."
  (let ((point (lem:current-point)))
    (lem:with-point ((p point))
      (lem:line-start p)
      (multiple-value-bind (start end rs re)
          (ppcre:scan *task-scanner* (lem:line-string p))
        (declare (ignore start end))
        (declare (ignore re))
        (unless rs (lem:editor-error "Not a task"))
        (let ((checked (char/= #\Space (char (lem:line-string p) (aref rs 0)))))
          (lem:character-offset p (aref rs 0))
          (lem:delete-character p 1)
          (lem:insert-character p (if checked #\Space #\x)))))))

;;; ---- where a click lands
;;;
;;; Lem finds the place of a click by counting the text of the buffer from
;;; the top of the window; here the marks are hidden, some replaced (• for
;;; -, │ and padding in tables), and headings and images take more rows.
;;; The place is found from what the overlays draw, as the view is placed.

(defun position-in-line (widths start target)
  "The index of the character of the line whose WIDTHS (see CHAR-WIDTHS),
from the index START, is drawn over the column TARGET counted from START;
and whether it is (NIL when TARGET is past the end of the line)."
  (loop :with column := 0
        :for i :from start :below (length widths)
        :do (incf column (aref widths i))
            (when (< target column)
              (return-from position-in-line (values i t))))
  (values (length widths) nil))

(defun markdown-point-at (window x y)
  "The point of the character that WINDOW, in markdown-live-mode, draws at
the cell X of its row Y, and whether X is on the text of the line."
  (let* ((buffer (lem:window-buffer window))
         (columns (text-columns window))
         (wrap (max 1 (1- columns)))
         (top 0))
    (lem:with-point ((point (lem:window-view-point window)))
      ;; the window may begin in the middle of a wrapped line
      (let ((skip (lem:point-charpos point)))
        (lem:line-start point)
        (loop
          (let* ((widths (char-widths buffer point))
                 (height (noted-rows buffer point))
                 (rows (if (and (not (lem:first-line-p point)) (hidden-line-p point))
                           0
                           (* height (wrapped-rows (reduce #'+ widths :start skip) columns)))))
            (when (< y (+ top rows))
              (multiple-value-bind (index within)
                  (position-in-line widths skip (+ (* (floor (- y top) height) wrap) x 1/2))
                (lem:character-offset point index)
                (return (values (lem:copy-point point :temporary) within))))
            (incf top rows)
            (setf skip 0)
            (unless (lem:line-offset point 1)
              (lem:line-end point)
              (return (values (lem:copy-point point :temporary) nil)))))))))

(defmethod lem-if:point-at-window-position ((implementation stele:stele) window x y)
  ;; only where the text is drawn otherwise than it is: elsewhere Lem counts it
  (when (lem:mode-active-p (lem:window-buffer window) 'markdown-live-mode)
    (markdown-point-at window x y)))

;;; ---- the hooks

(lem:add-hook (lem:variable-value 'lem:after-change-functions :global) 'forget-line-contexts)

(lem:add-hook lem:*post-command-hook* 'refresh-markdown-after-command)

(lem:add-hook lem:*window-scroll-functions* 'refresh-markdown-after-scroll)

(lem:add-hook lem:*window-size-change-functions* 'refresh-markdown-after-resize)

(lem:add-hook lem:*window-show-buffer-functions* 'refresh-markdown-after-show)

(lem:add-hook lem-markdown-mode:*markdown-mode-hook* 'turn-on-markdown-live)
