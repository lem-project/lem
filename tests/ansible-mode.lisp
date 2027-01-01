(defpackage :lem-tests/ansible-mode
  (:use :cl :rove :lem)
  (:import-from :lem-ansible-mode
                :ansible-mode
                :ansible-directory-p
                :detect-ansible-file)
  (:import-from :lem-yaml-mode
                :yaml-mode))
(in-package :lem-tests/ansible-mode)

(defun detected-mode (content)
  "Return the major mode that a yaml-mode buffer of CONTENT gets."
  (with-current-buffers ()
    (let ((buffer (make-buffer "*ansible-test*" :temporary t :enable-undo-p nil)))
      (change-buffer-mode buffer 'yaml-mode)
      (insert-string (buffer-point buffer) content)
      (detect-ansible-file buffer)
      (prog1 (buffer-major-mode buffer)
        (delete-buffer buffer)))))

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
        if: github.event_name == 'push'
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

(deftest keys-of-other-tools-are-not-ansible
  (testing "Home Assistant: `notify:' with `- name:' items under it"
    (ok (eq 'yaml-mode
            (detected-mode "notify:
  - name: pushover
    platform: pushover
"))))
  (testing "Filebeat and Helm: `hosts:' lists"
    (ok (eq 'yaml-mode
            (detected-mode "output.elasticsearch:
  hosts: [\"localhost:9200\"]
")))
    (ok (eq 'yaml-mode
            (detected-mode "ingress:
  hosts: []
"))))
  (testing "a `- hosts:' item with an empty inline list and `become:'"
    (ok (eq 'yaml-mode
            (detected-mode "- hosts: []
  become: yes"))))
  (testing "a `- hosts:' item with a whitespace-only inline list and `become:'"
    (ok (eq 'yaml-mode
            (detected-mode "- hosts: [ ]
  become: yes"))))
  (testing "a `- hosts:' item with a comment-only inline list and `become:'"
    (ok (eq 'yaml-mode
            (detected-mode "- hosts: [ # no entries
  ]
  become: yes"))))
  (testing "a `- hosts:' item with a non-empty inline list alone"
    (ok (eq 'yaml-mode
            (detected-mode "- hosts: [web, db]"))))
  (testing "a `- name:' item with `tasks:'"
    (ok (eq 'yaml-mode
            (detected-mode "- name: Deploy
  tasks:"))))
  (testing "a `- name:' item with `roles:'"
    (ok (eq 'yaml-mode
            (detected-mode "- name: Deploy
  roles:"))))
  (testing "Tekton: `when:' of a `- name:' item without a value on its line"
    (ok (eq 'yaml-mode
            (detected-mode "tasks:
  - name: deploy
    when:
      - input: x
"))))
  (testing "Argo Workflows: `when:' of a `- name:' task"
    (ok (eq 'yaml-mode
            (detected-mode "apiVersion: argoproj.io/v1alpha1
kind: Workflow
spec:
  templates:
  - name: main
    dag:
      tasks:
      - name: B
        template: echo
        when: \"{{tasks.A.outputs.result}} == heads\"
"))))
  (testing "a key at the column of a `- name:' item that was left"
    (ok (eq 'yaml-mode
            (detected-mode "items:
- name: a
other:
  become: yes
")))))

(deftest ansible-content-is-ansible
  (testing "a playbook"
    (ok (eq 'ansible-mode
            (detected-mode "- hosts: webservers
  tasks:
    - name: Install nginx
      apt:
        name: nginx
"))))
  (testing "a `- hosts: ' item with a non-empty inline list and `become:'"
    (ok (eq 'ansible-mode (detected-mode "- hosts: [web, db]
  become: yes"))))
  (testing "a `- hosts: ' item with a non-empty inline list and `tasks:'"
    (ok (eq 'ansible-mode (detected-mode "- hosts: [web]
  tasks:
    - name: Install nginx
      apt:
        name: nginx"))))
  (testing "a `- hosts: ' item with a non-empty inline list and `roles:'"
    (ok (eq 'ansible-mode (detected-mode "- hosts: [web]
  roles:
    - common"))))
  (testing "a task file: a `- name:' item with `become:'"
    (ok (eq 'ansible-mode
            (detected-mode "- name: Restart
  service:
    name: nginx
  become: true
"))))
  (testing "a task file: a `- name:' item with `register:'"
    (ok (eq 'ansible-mode
            (detected-mode "- name: Check
  command: uptime
  register: result
"))))
  (testing "a task file: a key of the task after a nested list"
    (ok (eq 'ansible-mode
            (detected-mode "- name: Install
  apt:
    name:
      - nginx
      - git
  become: true
"))))
  (testing "a task file: a key of the outer task after a `block:'"
    (ok (eq 'ansible-mode
            (detected-mode "- name: Outer
  block:
    - name: Inner
      apt:
        name: nginx
  become: true
"))))
  (testing "fully qualified modules"
    (ok (eq 'ansible-mode
            (detected-mode "- name: Copy
  ansible.builtin.copy:
    src: a
")))
    (ok (eq 'ansible-mode
            (detected-mode "- name: Mount
  ansible.posix.mount:
    path: /mnt
"))))
  (testing "a playbook of imports"
    (ok (eq 'ansible-mode (detected-mode "- import_playbook: web.yml
")))))

(deftest ansible-directories
  (testing "the directories of a role, playbooks, group_vars and host_vars"
    (ok (ansible-directory-p "/site/roles/web/tasks/main.yml"))
    (ok (ansible-directory-p "/site/roles/web/handlers/main.yml"))
    (ok (ansible-directory-p "/site/playbooks/site.yml"))
    (ok (ansible-directory-p "/site/group_vars/all.yml"))
    (ok (ansible-directory-p "/site/group_vars/web/vars.yml"))
    (ok (ansible-directory-p "/site/host_vars/db1.yml")))
  (testing "only the directories just above the file count"
    (ok (not (ansible-directory-p "/src/playbooks/.github/workflows/ci.yml")))
    (ok (not (ansible-directory-p "/src/roles/docs/mkdocs.yml")))
    (ok (not (ansible-directory-p "/site/tasks/main.yml")))
    (ok (not (ansible-directory-p "/site/config.yml")))))
