(uiop:define-package :lem-conf-mode/tests
  (:use :cl
        :rove
        :lem
        :lem-conf-mode)
  (:import-from :lem/language-mode
                :language-mode
                :line-comment
                :insertion-line-comment))
(in-package :lem-conf-mode/tests)

(defun make-conf-test-buffer (name text)
  (let ((buffer (make-buffer name
                             :temporary t
                             :enable-undo-p nil)))
    (insert-string (buffer-point buffer) text)
    buffer))

(defmacro with-conf-test-buffer ((var name text &optional mode) &body body)
  `(let ((,var (make-conf-test-buffer ,name ,text)))
     (unwind-protect
          (progn
            ,@(when mode
                `((change-buffer-mode ,var ',mode)))
            ,@body)
       (delete-buffer ,var))))

(defun guess-text (text)
  (let ((buffer (make-conf-test-buffer "*conf-guess*" text)))
    (unwind-protect
         (conf-guess-mode buffer)
      (delete-buffer buffer))))

(defun scan-buffer (buffer)
  (syntax-scan-region (buffer-start-point buffer)
                      (buffer-end-point buffer)))

(defun attribute-at (buffer line charpos)
  (with-point ((point (buffer-start-point buffer)))
    (line-offset point (1- line) charpos)
    (text-property-at point :attribute)))

(deftest test-mode-registration
  (testing "conf modes are registered with Emacs-compatible names"
    (ok (eq (find-mode "Conf") 'conf-mode))
    (ok (eq (find-mode "Conf[Unix]") 'conf-unix-mode))
    (ok (eq (find-mode "Conf[WinIni]") 'conf-windows-mode))
    (ok (eq (find-mode "Conf[JavaProp]") 'conf-javaprop-mode))
    (ok (eq (find-mode "Conf[Space]") 'conf-space-mode))
    (ok (eq (find-mode "Conf[Colon]") 'conf-colon-mode))))

(deftest test-mode-inheritance
  (testing "all conf modes derive from language-mode"
    (dolist (mode '(conf-mode
                    conf-unix-mode
                    conf-windows-mode
                    conf-javaprop-mode
                    conf-space-mode
                    conf-colon-mode))
      (ok (subtypep mode 'language-mode))))
  (testing "concrete modes do not derive from the generic dispatcher"
    (dolist (mode '(conf-unix-mode
                    conf-windows-mode
                    conf-javaprop-mode
                    conf-space-mode
                    conf-colon-mode))
      (ng (subtypep mode 'conf-mode)))))

(deftest test-file-associations
  (testing "known suffixes select the expected conf mode"
    (ok (eq (get-file-mode "settings.ini") 'conf-windows-mode))
    (ok (eq (get-file-mode "app.properties") 'conf-javaprop-mode))
    (ok (eq (get-file-mode "app.desktop") 'conf-unix-mode))
    (ok (eq (get-file-mode "module.la") 'conf-unix-mode))
    (ok (eq (get-file-mode "nginx.conf") 'conf-mode))
    (ok (eq (get-file-mode "app.cfg") 'conf-mode))
    (ok (eq (get-file-mode "sshd.service") 'conf-mode))
    (ok (eq (get-file-mode "backup.timer") 'conf-mode))
    (ok (eq (get-file-mode "/etc/fstab") 'conf-space-mode)))
  (testing "toml files are not claimed by conf-mode"
    (ok (not (eq (get-file-mode "Cargo.toml") 'conf-mode)))))

(deftest test-guess-mode
  (testing "content-based guessing follows Emacs conf--guess-mode"
    (ok (eq (guess-text "") 'conf-unix-mode))
    (ok (eq (guess-text "# comment") 'conf-unix-mode))
    (ok (eq (guess-text "; comment
[section]
key=value")
           'conf-windows-mode))
    (ok (eq (guess-text "name: value") 'conf-colon-mode))
    (ok (eq (guess-text "image/png png") 'conf-space-mode))
    (ok (eq (guess-text "// one
// two
// three
// four")
           'conf-javaprop-mode))
    (ok (eq (guess-text "key=value") 'conf-unix-mode))
    (ok (eq (guess-text "# comment
; comment")
           (if (uiop:os-windows-p)
               'conf-windows-mode
               'conf-unix-mode)))))

(deftest test-mode-setup
  (testing "Unix mode sets buffer-local variables"
    (with-conf-test-buffer (buffer "*conf-unix*" "key=value" conf-unix-mode)
      (ok (eq (buffer-major-mode buffer) 'conf-unix-mode))
      (ok (eq (buffer-syntax-table buffer)
              (mode-syntax-table 'conf-unix-mode)))
      (ok (variable-value 'enable-syntax-highlight :buffer buffer))
      (ok (equal "#" (variable-value 'line-comment :buffer buffer)))
      (ok (equal "# " (variable-value 'insertion-line-comment :buffer buffer)))
      (ok (not (variable-value 'indent-tabs-mode :buffer buffer)))
      (ok (= 8 (variable-value 'tab-width :buffer buffer)))))
  (testing "Windows mode uses semicolon comments"
    (with-conf-test-buffer (buffer "*conf-windows*" "key=value"
                                   conf-windows-mode)
      (ok (equal ";" (variable-value 'line-comment :buffer buffer)))
      (ok (equal "; " (variable-value 'insertion-line-comment :buffer buffer))))))

(deftest test-generic-dispatch
  (testing "conf-mode dispatches to the guessed concrete mode"
    (with-conf-test-buffer (buffer "*conf-dispatch*"
                                   "; comment
[section]
key=value")
      (change-buffer-mode buffer 'conf-mode)
      (ok (eq (buffer-major-mode buffer) 'conf-windows-mode))
      (ok (equal ";" (variable-value 'line-comment :buffer buffer))))))

(deftest test-unix-highlighting
  (testing "unix conf files highlight comments, sections, keys and indexes"
    (with-conf-test-buffer (buffer "*conf-unix-highlight*"
                                   "# comment
[section]
key = value
key2[1] = value2"
                                   conf-unix-mode)
      (scan-buffer buffer)
      (ok (eq (attribute-at buffer 1 0) 'syntax-comment-attribute))
      (ok (eq (attribute-at buffer 2 1) 'syntax-type-attribute))
      (ok (eq (attribute-at buffer 3 0) 'syntax-variable-attribute))
      (ok (eq (attribute-at buffer 4 0) 'syntax-variable-attribute))
      (ok (eq (attribute-at buffer 4 5) 'syntax-constant-attribute)))))

(deftest test-windows-highlighting
  (testing "windows conf files treat only ; as a comment"
    (with-conf-test-buffer (buffer "*conf-windows-highlight*"
                                   "; comment
# not a comment
key=value"
                                   conf-windows-mode)
      (scan-buffer buffer)
      (ok (eq (attribute-at buffer 1 0) 'syntax-comment-attribute))
      (ok (null (attribute-at buffer 2 0)))
      (ok (eq (attribute-at buffer 3 0) 'syntax-variable-attribute)))))

(deftest test-javaprop-highlighting
  (testing "properties keys and numeric segments are highlighted"
    (with-conf-test-buffer (buffer "*conf-javaprop-highlight*"
                                   "x.1.y = value
# comment"
                                   conf-javaprop-mode)
      (scan-buffer buffer)
      (ok (eq (attribute-at buffer 1 0) 'syntax-variable-attribute))
      (ok (eq (attribute-at buffer 1 2) 'syntax-constant-attribute))
      (ok (eq (attribute-at buffer 1 4) 'syntax-variable-attribute))
      (ok (eq (attribute-at buffer 2 0) 'syntax-comment-attribute)))))

(deftest test-space-and-colon-highlighting
  (testing "space-separated entries highlight their leading token"
    (with-conf-test-buffer (buffer "*conf-space-highlight*"
                                   "image/png png
[section]"
                                   conf-space-mode)
      (scan-buffer buffer)
      (ok (eq (attribute-at buffer 1 0) 'syntax-variable-attribute))
      (ok (eq (attribute-at buffer 2 1) 'syntax-type-attribute))))
  (testing "colon-separated entries highlight their key"
    (with-conf-test-buffer (buffer "*conf-colon-highlight*"
                                   "name: value"
                                   conf-colon-mode)
      (scan-buffer buffer)
      (ok (eq (attribute-at buffer 1 0) 'syntax-variable-attribute)))))

(deftest test-string-protection
  (testing "strings hide comment characters and never span lines"
    (with-conf-test-buffer (buffer "*conf-string*"
                                   "key = \"a # b\"
key2 = \"unterminated
[section]"
                                   conf-unix-mode)
      (scan-buffer buffer)
      (ok (eq (attribute-at buffer 1 9) 'syntax-string-attribute))
      (ok (eq (attribute-at buffer 3 1) 'syntax-type-attribute)))))
