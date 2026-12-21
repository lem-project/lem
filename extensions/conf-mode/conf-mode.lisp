(uiop:define-package :lem-conf-mode
  (:use :cl
        :lem
        :lem/language-mode)
  (:export :conf-mode
           :*conf-mode-hook*
           :conf-unix-mode
           :*conf-unix-mode-hook*
           :conf-windows-mode
           :*conf-windows-mode-hook*
           :conf-javaprop-mode
           :*conf-javaprop-mode-hook*
           :conf-space-mode
           :*conf-space-mode-hook*
           :conf-colon-mode
           :*conf-colon-mode-hook*
           :conf-guess-mode))
(in-package :lem-conf-mode)

(defvar *conf-mode-dispatching* nil
  "True while CONF-MODE redirects the current buffer to a concrete conf mode.
Used to prevent re-entrant dispatch when a mode hook calls CONF-MODE.")

;;; TextMate patterns

(defun make-conf-string-region (quote-char)
  "Return a single-line string region delimited by QUOTE-CHAR.
Unlike MAKE-TM-STRING-REGION the region also ends at end of line, so an
unbalanced quote cannot swallow the following lines."
  (let ((delimiter (string quote-char)))
    (make-tm-region delimiter
                    (concatenate 'string delimiter "|$")
                    :name 'syntax-string-attribute
                    :patterns (make-tm-patterns
                               (make-tm-match "\\\\.")))))

(defun make-conf-line-comment (comment)
  "Return a TextMate pattern highlighting COMMENT through end of line.
A plain match is used instead of MAKE-TM-LINE-COMMENT-REGION so that the
comment spans the whole line and wins against key patterns that can also
match a comment line."
  (make-tm-match (concatenate 'string comment ".*$")
                 :name 'syntax-comment-attribute))

(defun make-conf-tm-patterns (comment)
  "Return TextMate patterns for generic, Unix and Windows conf files.
COMMENT is the line-comment regex, either \"#\" or \";\"."
  (make-tm-patterns
   (make-conf-string-region #\")
   (make-conf-string-region #\')
   (make-conf-line-comment comment)
   (make-tm-match "^[ \\t]*\\[(.+)\\]"
                  :captures (vector nil
                                    (make-tm-name 'syntax-type-attribute)))
   (make-tm-match "^(?![ \\t]*\\[)[ \\t]*(.+?)(?:\\[(.*?)\\])?[ \\t]*="
                  :captures (vector nil
                                    (make-tm-name 'syntax-variable-attribute)
                                    (make-tm-name 'syntax-constant-attribute)))
   (make-tm-match "^[ \\t]*([^#=:\\n]+?)[ \\t]*\\{[^{}]*$"
                  :captures (vector nil
                                    (make-tm-name 'syntax-type-attribute)))))

(defun make-conf-javaprop-tm-patterns ()
  "Return TextMate patterns for Java .properties files."
  (make-tm-patterns
   (make-conf-string-region #\")
   (make-conf-string-region #\')
   (make-conf-line-comment "#")
   (make-tm-match
    (concatenate 'string
                 "^[ \\t]*(.+?)"
                 "(?:\\.([0-9]+)"
                 "(?:\\.(.+?)"
                 "(?:\\.([0-9]+)"
                 "(?:\\.(.+?)"
                 "(?:\\.([0-9]+)(\\..+?)?)?)?)?)?)?"
                 "([:= \\t]|$)")
    :captures
    (vector nil
            (make-tm-name 'syntax-variable-attribute)
            (make-tm-name 'syntax-constant-attribute)
            (make-tm-name 'syntax-variable-attribute)
            (make-tm-name 'syntax-constant-attribute)
            (make-tm-name 'syntax-variable-attribute)
            (make-tm-name 'syntax-constant-attribute)
            (make-tm-name 'syntax-variable-attribute)))))

(defun make-conf-space-tm-patterns ()
  "Return TextMate patterns for space-separated conf files."
  (make-tm-patterns
   (make-conf-string-region #\")
   (make-conf-string-region #\')
   (make-conf-line-comment "#")
   (make-tm-match "^[ \\t]*\\[(.+)\\]"
                  :captures (vector nil
                                    (make-tm-name 'syntax-type-attribute)))
   (make-tm-match "^[ \\t]*(.+?)[ \\t]*\\{[^{}]*$"
                  :captures (vector nil
                                    (make-tm-name 'syntax-type-attribute)))
   (make-tm-match "^[ \\t]*([^ \\t]+)"
                  :captures (vector nil
                                    (make-tm-name 'syntax-variable-attribute)))))

(defun make-conf-colon-tm-patterns ()
  "Return TextMate patterns for colon-separated conf files."
  (make-tm-patterns
   (make-conf-string-region #\")
   (make-conf-string-region #\')
   (make-conf-line-comment "#")
   (make-tm-match "^[ \\t]*\\[(.+)\\]"
                  :captures (vector nil
                                    (make-tm-name 'syntax-type-attribute)))
   (make-tm-match "^(?![ \\t]*\\[)[ \\t]*(.+?)[ \\t]*:"
                  :captures (vector nil
                                    (make-tm-name 'syntax-variable-attribute)))
   (make-tm-match "^[ \\t]*([^:\\n]+)[ \\t]*\\{[^{}]*$"
                  :captures (vector nil
                                    (make-tm-name 'syntax-type-attribute)))))

(defun make-conf-syntax-table (patterns &key (comment "#"))
  "Build a conf syntax table using TextMate PATTERNS and COMMENT prefix."
  (let ((table (make-syntax-table
                :symbol-chars '(#\- #\_ #\.)
                :string-quote-chars '(#\" #\')
                :escape-chars '(#\\)
                :paren-pairs '((#\( . #\)) (#\[ . #\]) (#\{ . #\}))
                :line-comment-string comment)))
    (set-syntax-parser table (make-tmlanguage :patterns patterns))
    table))

;;; Mode setup and selection

(defun setup-conf-mode (comment)
  "Set buffer-local variables shared by every conf mode.
COMMENT is the literal line-comment prefix, \"#\" or \";\"."
  (setf (variable-value 'enable-syntax-highlight) t
        (variable-value 'indent-tabs-mode) nil
        (variable-value 'tab-width) 8
        (variable-value 'line-comment) comment
        (variable-value 'insertion-line-comment)
        (concatenate 'string comment " ")))

(defun conf-guess-mode (buffer)
  "Return the conf mode symbol that best matches BUFFER's contents.
This is a port of Emacs `conf--guess-mode'; every line is counted, so
comment style and assignment separators decide between the variants."
  (check-type buffer buffer)
  (let ((unix 0) (win 0) (equal 0) (colon 0) (space 0) (jp 0))
    (with-point ((point (buffer-start-point buffer)))
      (loop
        (let ((line (string-left-trim '(#\Space #\Tab #\Page)
                                      (line-string point))))
          (cond
            ((zerop (length line)))
            ((char= (char line 0) #\#) (incf unix))
            ((char= (char line 0) #\;) (incf win))
            ((char= (char line 0) #\[))
            ((char= (char line 0) #\}))
            ((ppcre:register-groups-bind (operator)
                 ("^[^ \\t\\n=:]+(?:  ?[^ \\t\\n=:]+)*[ \\t]*([=:])" line)
               (if (string= operator "=")
                   (incf equal)
                   (incf colon))))
            ((ppcre:scan "^/[/*]" line) (incf jp))
            ((find #\{ line))
            (t (incf space))))
        (unless (line-offset point 1)
          (return))))
    (cond
      ((> jp (max unix win 3)) 'conf-javaprop-mode)
      ((> colon (max equal space)) 'conf-colon-mode)
      ((> space (max equal colon)) 'conf-space-mode)
      ((or (> win unix)
           (and (= win unix) (uiop:os-windows-p)))
       'conf-windows-mode)
      (t 'conf-unix-mode))))

(defun conf-dispatch-buffer (buffer)
  "Redirect BUFFER to the concrete conf mode guessed from its contents.
Do nothing while a dispatch is already in progress, which keeps a mode
hook that calls CONF-MODE from recursing."
  (unless *conf-mode-dispatching*
    (let ((*conf-mode-dispatching* t))
      (let ((mode (conf-guess-mode buffer)))
        (unless (eq mode 'conf-mode)
          (change-buffer-mode buffer mode))))))

;;; Syntax tables

(defvar *conf-syntax-table*
  (make-conf-syntax-table (make-conf-tm-patterns ";")
                          :comment ";"))

(defvar *conf-unix-syntax-table*
  (make-conf-syntax-table (make-conf-tm-patterns "#")))

(defvar *conf-windows-syntax-table*
  (make-conf-syntax-table (make-conf-tm-patterns ";")
                          :comment ";"))

(defvar *conf-javaprop-syntax-table*
  (make-conf-syntax-table (make-conf-javaprop-tm-patterns)))

(defvar *conf-space-syntax-table*
  (make-conf-syntax-table (make-conf-space-tm-patterns)))

(defvar *conf-colon-syntax-table*
  (make-conf-syntax-table (make-conf-colon-tm-patterns)))

;;; Major modes

(define-major-mode conf-mode language-mode
    (:name "Conf"
     :description "Configuration files; chooses a concrete syntax from the contents."
     :keymap *conf-mode-keymap*
     :syntax-table *conf-syntax-table*
     :mode-hook *conf-mode-hook*)
  "Major mode for configuration files.

The concrete syntax is guessed from the buffer contents.  Use
`conf-unix-mode', `conf-windows-mode', `conf-javaprop-mode',
`conf-space-mode' or `conf-colon-mode' to select a variant explicitly."
  (setup-conf-mode ";")
  (conf-dispatch-buffer (current-buffer)))

(define-major-mode conf-unix-mode language-mode
    (:name "Conf[Unix]"
     :description "Unix-style configuration files with # comments."
     :keymap *conf-unix-mode-keymap*
     :syntax-table *conf-unix-syntax-table*
     :mode-hook *conf-unix-mode-hook*)
  "Major mode for Unix-style configuration files with # comments."
  (setup-conf-mode "#"))

(define-major-mode conf-windows-mode language-mode
    (:name "Conf[WinIni]"
     :description "Windows/INI configuration files with ; comments."
     :keymap *conf-windows-mode-keymap*
     :syntax-table *conf-windows-syntax-table*
     :mode-hook *conf-windows-mode-hook*)
  "Major mode for Windows/INI configuration files with ; comments."
  (setup-conf-mode ";"))

(define-major-mode conf-javaprop-mode language-mode
    (:name "Conf[JavaProp]"
     :description "Java .properties configuration files."
     :keymap *conf-javaprop-mode-keymap*
     :syntax-table *conf-javaprop-syntax-table*
     :mode-hook *conf-javaprop-mode-hook*)
  "Major mode for Java .properties configuration files."
  (setup-conf-mode "#"))

(define-major-mode conf-space-mode language-mode
    (:name "Conf[Space]"
     :description "Space-separated configuration files."
     :keymap *conf-space-mode-keymap*
     :syntax-table *conf-space-syntax-table*
     :mode-hook *conf-space-mode-hook*)
  "Major mode for space-separated configuration files."
  (setup-conf-mode "#"))

(define-major-mode conf-colon-mode language-mode
    (:name "Conf[Colon]"
     :description "Colon-separated configuration files."
     :keymap *conf-colon-mode-keymap*
     :syntax-table *conf-colon-syntax-table*
     :mode-hook *conf-colon-mode-hook*)
  "Major mode for colon-separated configuration files."
  (setup-conf-mode "#"))

;;; File associations

(define-file-type ("conf" "cfg" "config" "cnf"
                   "service" "socket" "timer" "mount" "path" "target"
                   "slice" "scope" "swap" "device" "automount")
  conf-mode)

(define-file-type ("ini") conf-windows-mode)
(define-file-type ("desktop") conf-unix-mode)
(define-file-type ("properties") conf-javaprop-mode)
(define-file-type ("la") conf-unix-mode)

(define-file-associations conf-space-mode
  ((:file-namestring "fstab")))
