# Ansible Mode for Lem

`ansible-mode` is a major mode for editing Ansible playbooks, tasks, roles, and configuration files in the Lem editor. It extends `yaml-mode` with automatic file detection and Language Server Protocol (LSP) support.

## Features

- **YAML Syntax & Formatting**: Inherits YAML syntax highlighting, indentation settings (2 spaces, tabs disabled), and line comment rules (`#`).
- **Automatic File Detection**: Automatically detects Ansible files and switches the buffer mode when opening or saving YAML files matching Ansible patterns.
- **Language Server Protocol (LSP)**: Built-in integration with `ansible-language-server` for autocompletion, validation, hover documentation, and syntax diagnostics.

## Requirements

To use Language Server features, install the official Ansible Language Server:

```bash
npm install -g @ansible/ansible-language-server
```

For more details on the language server, see the [Ansible Language Server Documentation](https://docs.ansible.com/projects/vscode-ansible/als/).

## Usage

### Automatic Activation

When opening a YAML file (`.yaml` or `.yml`) in an Ansible directory, or whose first 30 lines have keys that only Ansible uses, the buffer is automatically switched to `ansible-mode`. See "File Detection Details" below.

The detection also runs before saving a file to ensure newly authored playbooks transition to `ansible-mode`.

### Manual Activation

You can activate `ansible-mode` manually in any buffer:

```
M-x ansible-mode
```

### Enabling LSP

Once `ansible-language-server` is installed on your system, start LSP support in the current buffer:

```
M-x lsp-mode
```

To automatically start LSP whenever `ansible-mode` is activated, add a hook to your initialization file.

## Configuration

Add the following to your Lem configuration file (`~/.lem/init.lisp` or `~/.config/lem/init.lisp`):

### Automatic LSP Activation

```lisp
(add-hook lem-ansible-mode:*ansible-mode-hook*
          'lem-lsp-mode:lsp-mode)
```

### Custom Keybindings

You can bind mode-specific commands using `*ansible-mode-keymap*`:

```lisp
(define-key lem-ansible-mode:*ansible-mode-keymap* "C-c C-k" 'your-custom-command)
```

### Custom Mode Hooks

You can run custom logic when entering `ansible-mode`:

```lisp
(add-hook lem-ansible-mode:*ansible-mode-hook*
          (lambda ()
            (setf (variable-value 'tab-width :buffer (current-buffer)) 2)))
```

## File Detection Details

A buffer in `yaml-mode` is switched to `ansible-mode` when either:

- its file is in a directory of an Ansible project, just above the file: `roles/<role>/tasks`, `handlers`, `defaults`, `vars` or `meta`, or `playbooks/`, `group_vars/` or `host_vars/` (also `group_vars/<group>/` and `host_vars/<host>/`). Where the project itself is does not count: `~/src/playbooks/.github/workflows/ci.yml` is not an Ansible file; or
- its first 30 lines have
  - a key that only Ansible uses: `import_playbook:`, `import_tasks:`, `include_tasks:`, `import_role:`, `include_role:`, `gather_facts:`, a module of the `ansible.` namespace (`ansible.builtin.copy:`, `ansible.posix.mount:`), any `ansible.builtin.` name, or a play's `- hosts: <pattern>`; or
  - a play with a non-empty inline hosts list (`- hosts: [web, db]`) where the same item contains `tasks:`, `roles:` or `become:` with a value on its line; or
  - a task: a `- name:` item with one of `become:`, `become_user:`, `register:`, `delegate_to:`, `notify:`, `with_items:`, `changed_when:`, `failed_when:` or `hosts:` with a value on its line, as a key of that item (also after a nested list or `block:`). Other tools use these keys too, so they count only there. `when:` and `loop:` do not count: Argo Workflows tasks have them.

`- name:` alone does not make a file an Ansible file: GitHub Actions workflows and many other YAML files have it. A hosts list alone does not make a file an Ansible file, as other YAML configurations such as Kubernetes Ingress use hosts lists too.

A task file that matches none of the above (outside a role, with short module names only) can be switched with `M-x ansible-mode`.
