(defpackage :lem-tests/ansible-mode
  (:use :cl :rove :lem)
  (:import-from :lem-ansible-mode
                :ansible-mode
                :detect-ansible-file)
  (:import-from :lem-yaml-mode
                :yaml-mode))
(in-package :lem-tests/ansible-mode)

(defun detected-mode (content &optional (filename "project/config.yml"))
  "Return the major mode that a YAML buffer of CONTENT visiting FILENAME gets.
FILENAME is relative to a temporary directory, made for the test."
  (let ((root (uiop:ensure-directory-pathname
               (merge-pathnames (format nil "lem-ansible-test-~D/" (random 1000000))
                                (uiop:temporary-directory)))))
    (unwind-protect
         (let ((pathname (merge-pathnames filename root)))
           (ensure-directories-exist pathname)
           (with-current-buffers ()
             (let ((buffer (make-buffer "*ansible-test*" :temporary t :enable-undo-p nil)))
               (setf (buffer-filename buffer) (namestring pathname))
               (change-buffer-mode buffer 'yaml-mode)
               (insert-string (buffer-point buffer) content)
               (detect-ansible-file buffer)
               (prog1 (buffer-major-mode buffer)
                 (delete-buffer buffer)))))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(deftest yaml-with-name-entries-is-not-ansible
  (testing "a GitHub Actions workflow"
    (ok (eq 'yaml-mode
            (detected-mode "name: CI
on: push
jobs:
  test:
    runs-on: ubuntu-latest
    steps:
      - name: Checkout
        uses: actions/checkout@v4
      - name: Test
        run: make test
"))))
  (testing "a list of rules, as in contract.yml"
    (ok (eq 'yaml-mode
            (detected-mode "version: 2
rules:
  - name: defpackage_rule
    prompt: |
      The first form must be defpackage.
")))))

(deftest ansible-content-is-ansible
  (testing "a playbook"
    (ok (eq 'ansible-mode
            (detected-mode "- name: Set up web servers
  hosts: webservers
  tasks:
    - name: Install nginx
      apt:
        name: nginx
"))))
  (testing "a task file with Ansible keywords"
    (ok (eq 'ansible-mode
            (detected-mode "- name: Restart
  service:
    name: nginx
  become: true
"))))
  (testing "a fully qualified module"
    (ok (eq 'ansible-mode
            (detected-mode "- name: Copy
  ansible.builtin.copy:
    src: a
    dest: b
"))))
  (testing "a playbook of imports"
    (ok (eq 'ansible-mode (detected-mode "- import_playbook: web.yml
")))))

(deftest ansible-directories-are-ansible
  (let ((tasks "- name: Install
  apt:
    name: nginx
"))
    (testing "the tasks of a role"
      (ok (eq 'ansible-mode (detected-mode tasks "site/roles/web/tasks/main.yml"))))
    (testing "group_vars"
      (ok (eq 'ansible-mode (detected-mode "http_port: 80
" "site/group_vars/all.yml"))))
    (testing "a tasks directory outside a role"
      (ok (eq 'yaml-mode (detected-mode tasks "site/tasks/main.yml"))))))
