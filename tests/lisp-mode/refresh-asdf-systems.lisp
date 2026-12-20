(defpackage :lem-tests/lisp-mode/refresh-asdf-systems
  (:use :cl :rove)
  (:import-from :lem-lisp-mode))
(in-package :lem-tests/lisp-mode/refresh-asdf-systems)

;;; The form lisp-refresh-asdf-systems evaluates in the connection's Lisp,
;;; evaluated here in the test's own, whose source registry it reinitializes
;;; (and gives back as it was after).  asdf:clear-source-registry is not
;;; called: the lookup after it initializes the registry with no parameter,
;;; which forgets the configuration it was given.  The source registry is
;;; searched directly, not with asdf:find-system: inside an ASDF session, as
;;; under asdf:test-system, a system not found is remembered as not found.

(defun random-name (prefix)
  "PREFIX followed by a random lowercase suffix, new on each run: SBCL's
random state is the same at each start."
  (string-downcase (format nil "~A~36R" prefix (random (expt 36 8) (make-random-state t)))))

(defun call-with-source-tree (function)
  "Call FUNCTION with a new empty directory that ASDF's source registry
scans, besides what it scanned before, then put the registry back."
  (let ((parameter asdf/source-registry:*source-registry-parameter*)
        (directory (uiop:ensure-directory-pathname
                    (merge-pathnames (format nil "~A/" (random-name "lem-refresh-asdf-"))
                                     (truename (uiop:temporary-directory))))))
    (ensure-directories-exist directory)
    (unwind-protect
         (progn
           (asdf:initialize-source-registry
            `(:source-registry (:tree ,directory) :inherit-configuration))
           (funcall function directory))
      (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore)
      (asdf:initialize-source-registry parameter))))

;;; The connection's Lisp may be another process, without Lem's packages: the
;;; form, and the code it reads, may name only symbols that every Lisp with
;;; ASDF has.
(defun form-symbols (form)
  "The symbols in FORM and in the code of the strings it reads, read in
CL-USER as the form does."
  (let ((symbols '()))
    (labels ((walk (x)
               (typecase x
                 (symbol (push x symbols))
                 (string (when (search "(" x)
                           (walk (let ((*package* (find-package "CL-USER")))
                                   (read-from-string x)))))
                 (cons (walk (car x)) (walk (cdr x))))))
      (walk form))
    symbols))

(deftest the-form-names-no-symbol-of-lem
  (let ((allowed (mapcar #'find-package '("COMMON-LISP" "COMMON-LISP-USER" "KEYWORD" "ASDF/INTERFACE"
                                          "ASDF/SOURCE-REGISTRY" "UIOP/FILESYSTEM" "UIOP/PACKAGE"
                                          "UIOP/CONFIGURATION"))))
    (ok (every (lambda (symbol)
                 (or (null (symbol-package symbol))
                     (member (symbol-package symbol) allowed)))
               (form-symbols (lem-lisp-mode/internal::refresh-asdf-systems-form))))))

(deftest refreshing-finds-a-system-added-since
  ;; Lowercase: ASDF keys the .asd files it finds by their downcased name.
  (let ((name (random-name "lem-refresh-asdf-test-")))
    (call-with-source-tree
     (lambda (directory)
       (with-open-file (out (merge-pathnames (format nil "~A.asd" name) directory)
                            :direction :output :if-exists :supersede)
         (format out "(defsystem ~S)~%" name))
       (ng (asdf/source-registry:sysdef-source-registry-search name)
           "not found before, as the registry was scanned before it came")
       (ok (stringp (eval (lem-lisp-mode/internal::refresh-asdf-systems-form))))
       (ok (asdf/source-registry:sysdef-source-registry-search name)
           "but found once it is refreshed")))
    (ng (asdf/source-registry:sysdef-source-registry-search name)
        "and gone again with the registry as it was")))

(deftest refreshing-goes-on-past-a-local-projects-directory-it-cannot-index
  (let ((name (random-name "lem-refresh-asdf-test-"))
        (directories (uiop:find-symbol* "*LOCAL-PROJECT-DIRECTORIES*" "QUICKLISP-CLIENT" nil)))
    (call-with-source-tree
     (lambda (directory)
       (with-open-file (out (merge-pathnames (format nil "~A.asd" name) directory)
                            :direction :output :if-exists :supersede)
         (format out "(defsystem ~S)~%" name))
       ;; One local-projects directory is missing.  Another has a directory
       ;; where Quicklisp writes its index, which it fails to replace.  The
       ;; last is fine, and is still indexed.
       (let ((missing (merge-pathnames "no-such-directory/" directory))
             (unindexable (merge-pathnames "unindexable/" directory))
             (fine (merge-pathnames "fine/" directory)))
         (ensure-directories-exist (merge-pathnames "system-index.txt/" unindexable))
         (ensure-directories-exist fine)
         (with-open-file (out (merge-pathnames "lem-refresh-asdf-fine.asd" fine)
                              :direction :output :if-exists :supersede)
           (format out "(defsystem \"lem-refresh-asdf-fine\")~%"))
         (if directories
             (progv (list directories) (list (list missing unindexable fine))
               (let ((message (eval (lem-lisp-mode/internal::refresh-asdf-systems-form))))
                 ;; The directory as the form names it: the error's own
                 ;; text has its index file's path.
                 (ok (search (format nil "~A: " unindexable) message)
                     "it tells of the directory it could not index")
                 (ng (search "no-such-directory" message)
                     "but not of one that does not exist, which it skips")
                 (ok (uiop:file-exists-p (merge-pathnames "system-index.txt" fine))
                     "and indexes the one after it")))
             (skip "Quicklisp is not loaded"))
         (ok (asdf/source-registry:sysdef-source-registry-search name)
             "and still refreshes ASDF's source registry"))))))

(deftest refreshing-keeps-the-registry-if-it-cannot-rebuild-it
  (let ((name (random-name "lem-refresh-asdf-test-")))
    (call-with-source-tree
     (lambda (directory)
       (with-open-file (out (merge-pathnames (format nil "~A.asd" name) directory)
                            :direction :output :if-exists :supersede)
         (format out "(defsystem ~S)~%" name))
       (eval (lem-lisp-mode/internal::refresh-asdf-systems-form))
       (ok (asdf/source-registry:sysdef-source-registry-search name) "found once refreshed")
       ;; A configuration ASDF cannot read, as a broken .conf file would be.
       (setf asdf/source-registry:*source-registry-parameter* '(:source-registry (:no-such-directive)))
       (let ((message (eval (lem-lisp-mode/internal::refresh-asdf-systems-form))))
         (ok (search "ASDF's source registry" message) "a refresh that cannot rebuild it tells so")
         (ok (asdf/source-registry:sysdef-source-registry-search name)
             "and leaves the registry as it was"))))))
