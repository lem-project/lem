(pushnew ':lem-minimal-build *features*)
#+miser
(require "asdf")

#+miser
(asdf:load-system "lem-ncurses")
#-miser
(ql:quickload :lem-ncurses)

(lem:init-at-build-time)

#+miser
(progn
  ;; Foreign library handles do not survive saving a Miser executable.
  (defun start-lem ()
    (cffi:use-foreign-library charms/ll::libcurses)
    (lem:main))
  (cffi:close-foreign-library 'charms/ll::libcurses)
  (miser-exe:save-executable "lem" :toplevel 'start-lem))

#-miser
(sb-ext:save-lisp-and-die "lem"
                          :toplevel #'lem:main
                          :executable t)
