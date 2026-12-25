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

(defun first-lines (buffer n)
  "Return the first N lines of BUFFER."
  (with-point ((point (buffer-point buffer)))
    (buffer-start point)
    (loop :repeat n
          :collect (line-string point)
          :while (line-offset point 1))))

(defun indentation (line)
  "Return the number of spaces at the start of LINE."
  (or (position #\Space line :test-not #'char=) (length line)))

(defun ansible-directory-p (filename)
  "Return true when FILENAME is in a directory of an Ansible project: the tasks,
handlers, defaults, vars or meta of a role (roles/ROLE/tasks/), playbooks/,
group_vars/ or host_vars/ (also group_vars/GROUP/, host_vars/HOST/).  Only the
directories just above the file count, not where the project is."
  (destructuring-bind (&optional parent grandparent great-grandparent &rest rest)
      (reverse (remove-if-not #'stringp (pathname-directory filename)))
    (declare (ignore rest))
    (flet ((one-of-p (directory names)
             (member directory names :test #'equal)))
      (or (one-of-p parent '("playbooks" "group_vars" "host_vars"))
          (one-of-p grandparent '("group_vars" "host_vars"))
          (and (equal great-grandparent "roles")
               (one-of-p parent '("tasks" "handlers" "defaults" "vars" "meta")))))))

(defun ansible-content-p (lines)
  "Return true when LINES look like an Ansible playbook or task file.
A key that only Ansible uses is enough.  Keys that other YAML files use too
(`become:', `register:', `notify:' ...) count only with a value on their line,
as keys of a `- name:' item: a task.  `when:' and `loop:' do not count, as
Argo Workflows tasks have them too, nor does `- name:' alone: GitHub Actions
workflows and many other YAML files have it."
  ;; ITEM-COLUMNS: the key columns of the `- name:' items the line is in,
  ;; innermost first.
  (let ((item-columns '()))
    (dolist (line lines nil)
      (let ((column (indentation line)))
        (when (ppcre:scan "^\\s*[^\\s#]" line)
          (loop :while (and item-columns (< column (first item-columns)))
                :do (pop item-columns)))
        (when (or (ppcre:scan "^\\s*(?:-\\s+)?(?:import_playbook|import_tasks|include_tasks|import_role|include_role|gather_facts|ansible\\.\\w+\\.\\w+)\\s*:(?:\\s|$)|^\\s*-\\s+hosts\\s*:\\s*[\\w\"']|ansible\\.builtin\\."
                              line)
                  (and (member column item-columns)
                       (ppcre:scan "^\\s*(?:hosts\\s*:\\s*[\\w\"']|(?:become|become_user|register|delegate_to|notify|with_items|changed_when|failed_when)\\s*:\\s+\\S)"
                                   line)))
          (return t))
        (multiple-value-bind (start end reg-starts reg-ends)
            (ppcre:scan "^\\s*-\\s+(name)\\s*:" line)
          (declare (ignore end reg-ends))
          (when start
            (push (aref reg-starts 0) item-columns)))))))

(defun detect-ansible-file (buffer)
  "Detect if BUFFER is an Ansible file and change its major mode to `ansible-mode`."
  (when (and (eq (buffer-major-mode buffer) 'lem-yaml-mode:yaml-mode)
             (or (and (buffer-filename buffer)
                      (ansible-directory-p (buffer-filename buffer)))
                 (ansible-content-p (first-lines buffer 30))))
    (change-buffer-mode buffer 'ansible-mode)))

;; hooks to detect file automatically
(add-hook *find-file-hook* 'detect-ansible-file)
(add-hook (variable-value 'before-save-hook :global) 'detect-ansible-file -1)
