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

(defun call-with-source-tree (function)
  "Call FUNCTION with a new empty directory that ASDF's source registry
scans, besides what it scanned before, then put the registry back."
  (let ((parameter asdf/source-registry:*source-registry-parameter*)
        (directory (uiop:ensure-directory-pathname
                    (merge-pathnames (format nil "lem-refresh-asdf-~36R/" (random (expt 36 8)))
                                     (truename (uiop:temporary-directory))))))
    (ensure-directories-exist directory)
    (unwind-protect
         (progn
           (asdf:initialize-source-registry
            `(:source-registry (:tree ,directory) :inherit-configuration))
           (funcall function directory))
      (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore)
      (asdf:initialize-source-registry parameter))))

(deftest refreshing-finds-a-system-added-since
  ;; Lowercase: ASDF keys the .asd files it finds by their downcased name.
  (let ((name (string-downcase (format nil "lem-refresh-asdf-test-~36R" (random (expt 36 8))))))
    (call-with-source-tree
     (lambda (directory)
       (with-open-file (out (merge-pathnames (format nil "~A.asd" name) directory)
                            :direction :output)
         (format out "(defsystem ~S)~%" name))
       (ng (asdf/source-registry:sysdef-source-registry-search name)
           "not found before, as the registry was scanned before it came")
       (ok (stringp (eval (lem-lisp-mode/internal::refresh-asdf-systems-form))))
       (ok (asdf/source-registry:sysdef-source-registry-search name)
           "but found once it is refreshed")))
    (ng (asdf/source-registry:sysdef-source-registry-search name)
        "and gone again with the registry as it was")))
