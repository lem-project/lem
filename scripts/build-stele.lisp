;;; Build Lem with the Stele frontend (frontends/stele/), drawn by Clairn.
;;; Clairn's systems are found in the checkout named by $CLAIRN, else in
;;; ~/src/clairn/.

(let ((clairn (or (uiop:getenv-absolute-directory "CLAIRN")
                  (merge-pathnames "src/clairn/" (user-homedir-pathname)))))
  (unless (probe-file (merge-pathnames "clairn.asd" clairn))
    (error "Clairn is not in ~A: set CLAIRN to the directory of a checkout of ~
https://github.com/cxxxr/clairn" clairn))
  (push clairn asdf:*central-registry*))

(ql:quickload :lem-stele)

(lem:init-at-build-time)

(sb-ext:save-lisp-and-die "lem"
                          :toplevel #'lem:main
                          :executable t)
