(defpackage :lem-ansible-mode
  (:use :cl :lem :lem/language-mode :lem/language-mode-tools :lem-yaml-mode)
  (:export :*ansible-mode-hook*
           :*ansible-mode-keymap*
           :ansible-mode))
(in-package :lem-ansible-mode)


(define-major-mode ansible-mode yaml-mode
    (:name "Ansible"
     :description "Major mode for editing Ansible playbooks and tasks."
     :keymap *ansible-mode-keymap*
     :syntax-table lem-yaml-mode:*yaml-syntax-table*
     :mode-hook *ansible-mode-hook*)
  (setf (variable-value 'enable-syntax-highlight) t
        (variable-value 'indent-tabs-mode) nil
        (variable-value 'tab-width) 2
        (variable-value 'calc-indent-function) 'nil
        (variable-value 'line-comment) "#"))

(defun buffer-match-regex-n-p (buffer regex n)
  "Scan the first N lines of BUFFER to determine if any line matches REGEX."
  (with-point ((point (buffer-point buffer)))
    (buffer-start point)
    (loop
      :repeat n
      :do (when (ppcre:scan regex (line-string point))
            (return t))
      :while (line-offset point 1))))

(defun ansible-directory-p (filename)
  "Return true when FILENAME is in a directory of an Ansible project: the tasks,
handlers, defaults, vars or meta of a role, playbooks, group_vars or host_vars."
  (let ((directories (remove-if-not #'stringp (pathname-directory filename))))
    (or (intersection '("playbooks" "group_vars" "host_vars") directories
                      :test #'string=)
        (loop :for (parent role directory) :on directories
              :thereis (and (string= parent "roles")
                            role
                            (member directory '("tasks" "handlers" "defaults" "vars" "meta")
                                    :test #'equal))))))

(defun ansible-content-p (buffer)
  "Return true when the first lines of BUFFER have keys that only Ansible uses.
`- name:' alone is not one: GitHub Actions workflows and many other YAML
files have it."
  (buffer-match-regex-n-p
   buffer
   "^\\s*(?:-\\s+)?(?:hosts:\\s*\\S|(?:import_playbook|import_tasks|include_tasks|import_role|include_role|gather_facts|become|become_user|register|notify|delegate_to|with_items|ansible\\.\\w+\\.\\w+)\\s*:(?:\\s|$))|ansible\\.builtin\\."
   30))

(defun detect-ansible-file (buffer)
  "Detect if BUFFER is an Ansible file and change its major mode to `ansible-mode`."
  (when (and (eq (buffer-major-mode buffer) 'lem-yaml-mode:yaml-mode)
             (or (and (buffer-filename buffer)
                      (ansible-directory-p (buffer-filename buffer)))
                 (ansible-content-p buffer)))
    (change-buffer-mode buffer 'ansible-mode)))

;; hooks to detect file automatically
(add-hook *find-file-hook* 'detect-ansible-file)
(add-hook (variable-value 'before-save-hook :global) 'detect-ansible-file -1)