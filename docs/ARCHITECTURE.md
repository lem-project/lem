---
title: "ARCHITECTURE"
repo: "lem"
version: "v1"
generated_at: "2025-12-12T21:58:54Z"
commit: "3256fcfede25bf797659f35b57e3334058520516"
confidence: "High"
---

# Lem Editor Architecture

## 1. Overview

### Purpose
Lem is a text editor written in Common Lisp, designed to bring the distance between code and its execution state as close to zero as possible. Users can see the results of their program while editing, and visually follow the behavior of running code in real time.

### Key Use Cases
- Interactive Lisp development with REPL integration
- General-purpose text editing with syntax highlighting
- LSP (Language Server Protocol) support for multiple languages
- Vi-mode emulation for Vim users

### Non-Goals
- Rather than imitating Emacs or Vim, Lem pursues its own unique approach

## 2. System Architecture

```mermaid
flowchart TB
    subgraph Frontends
        SDL2[SDL2 Frontend]
        NCurses[NCurses Frontend]
        Webview[Webview Frontend]
        Server[Server/JSONRPC Frontend]
    end

    subgraph Core["Core (lem/core)"]
        Interface[Interface Layer]
        EventQueue[Event Queue]
        CommandLoop[Command Loop]
        Buffer[Buffer System]
        Window[Window System]
        Keymap[Keymap System]
        Mode[Mode System]
    end

    subgraph Extensions
        LispMode[Lisp Mode]
        LSPMode[LSP Mode]
        ViMode[Vi Mode]
        LanguageModes[Language Modes]
        Terminal[Terminal]
        Legit[Git Integration]
    end

    SDL2 --> Interface
    NCurses --> Interface
    Webview --> Interface
    Server --> Interface

    Interface --> EventQueue
    EventQueue --> CommandLoop
    CommandLoop --> Buffer
    CommandLoop --> Window
    CommandLoop --> Keymap
    Keymap --> Mode
    Mode --> Extensions
```

## 3. Execution Flow

```mermaid
sequenceDiagram
    participant User
    participant Frontend
    participant Interface
    participant EventQueue
    participant CommandLoop
    participant Keymap
    participant Command
    participant Buffer

    User->>Frontend: Key Press / Mouse Event
    Frontend->>Interface: send-event(event)
    Interface->>EventQueue: enqueue(event)
    EventQueue->>CommandLoop: receive-event()
    CommandLoop->>Keymap: lookup-keybind(key)
    Keymap-->>CommandLoop: command
    CommandLoop->>Command: call-command(cmd, arg)
    Command->>Buffer: modify buffer
    Buffer-->>Command: result
    CommandLoop->>Frontend: redraw-display()
    Frontend->>User: Updated display
```

### Startup Sequence

1. Entry point: `main` or `lem` (both in `src/lem.lisp`); `lem` parses the command-line arguments and calls `launch`
2. `launch` configures logging and handles `--help` and `--version`
3. If an editor is already running (`*in-the-editor*`), `launch` only applies the arguments to it. Otherwise `get-default-implementation` (`src/interface.lisp`) selects the frontend, trying the one named by `--interface` first
4. Call `invoke-frontend` with the selected implementation
5. Frontend creates display and starts event loop
6. `run-editor-thread` spawns the editor thread
7. In the editor thread, `setup` initializes the first frame and syntax scanner
8. `toplevel-command-loop` (`src/interp.lisp`) first calls `init`, then starts `command-loop` to process commands
9. `init` runs `*before-init-hook*`, loads user configuration (unless `--without-init-file` is given) from `init.lisp` in the config directory or `~/.lemrc`, runs `*after-init-hook*`, and applies the remaining command-line arguments

## 4. Modules & Dependencies

### Layer Structure

| Layer | Description | Location |
|-------|-------------|----------|
| Core | Editor kernel, buffer/window/keymap management | `src/` |
| Frontends | Platform-specific display implementations | `frontends/` |
| Extensions | Language modes, LSP, Vi-mode, etc. | `extensions/` |
| Contrib | Community-contributed modules | `contrib/` |

### Core Modules

| Module | Purpose | Key Files |
|--------|---------|-----------|
| `lem/core` | Main editor system | `src/lem.lisp`, `src/interp.lisp` |
| `buffer` | Text buffer management | `src/buffer/internal/buffer.lisp` |
| `window` | Window tree and display | `src/window/` |
| `keymap` | Key binding system | `src/keymap.lisp` |
| `mode` | Major/minor mode system | `src/mode.lisp` |
| `command` | Command definition and execution | `src/defcommand.lisp`, `src/command.lisp` |
| `interface` | Frontend abstraction layer | `src/interface.lisp` |
| `event-queue` | Async event handling | `src/event-queue.lisp` |

### External Dependencies (`lem/core` in `lem.asd`)

- `bordeaux-threads` - Threading primitives
- `cl-ppcre` - Regex support
- `alexandria` - Common Lisp utilities
- `trivia` - Pattern matching
- `yason` - JSON parsing
- `log4cl` - Logging

The list is not exhaustive; see the `:depends-on` of `lem/core`. `lem/core` does not depend on `dexador` (HTTP client; used by the optional `lem/deepl` system and by extensions such as `lem-lisp-mode`) or on `micros` (SLIME/Swank integration; used by extensions such as `lem-lisp-mode`, `lem-language-server` and `lem-coalton-mode`).

### Frontend Implementations

| Frontend | Package | Transport |
|----------|---------|-----------|
| SDL2 | `lem-sdl2` | Native graphics |
| SDL3 | `lem-sdl3` | Native graphics (experimental) |
| NCurses | `lem-ncurses` | Terminal |
| Webview | `lem-webview` | WebKit/Chromium |
| Server | `lem-server` | JSON-RPC over WebSocket |

## 5. Data Model

### Buffer

```
Buffer
├── name: string
├── filename: pathname (optional)
├── directory: pathname
├── point: Point (cursor position)
├── start-point / end-point: Point
├── mark: Mark
├── major-mode: symbol
├── minor-modes: list of symbols
├── syntax-table: SyntaxTable
├── variables: hash-table (buffer-local variables)
├── modified-p: boolean
├── read-only-p: boolean
├── encoding: encoding specification
└── edit-history / redo-stack: undo/redo support
```
- Reference: the `buffer` class in `src/buffer/internal/buffer.lisp`

### Point

A point represents a position in a buffer (line + character offset).

### Window

Windows display buffers and are organized in a tree structure for splitting.

### Keymap

A keymap holds prefix bindings (a key mapped to a command, another prefix or another keymap) and a list of child keymaps. `lookup-keybind` searches from the root keymap, falling back to the `undef-hook` of a keymap (e.g. self-insert).
- Reference: the `prefix` and `keymap` classes and `lookup-keybind` in `src/keymap.lisp`

## 6. External Integrations

### LSP (Language Server Protocol)
- Package: `lem-lsp-mode`
- Transport: TCP or stdio
- Reference: `extensions/lsp-mode/lsp-mode.lisp`
- Supports: completion, hover, definition, references, formatting, rename, etc.

### SLIME/Swank (Lisp Development)
- Package: `lem-lisp-mode`
- Provides REPL, debugger, inspector for Common Lisp

### Git (Legit)
- Package: `lem-legit`
- Git status, commit, diff integration

## 7. Configuration

### Environment Variables

| Variable | Purpose |
|----------|---------|
| `LEM_HOME` | Override default config directory |

### Config Locations (`lem-home` in `src/config.lisp`, `load-init-file` in `src/lem.lisp`)
- Config directory (`lem-home`), first match wins:
  1. `$LEM_HOME`
  2. `~/.lem/`, if it exists
  3. `$XDG_CONFIG_HOME/lem/` (usually `~/.config/lem/`)
- User init: `init.lisp` in the config directory
- Alternative: `~/.lemrc`, loaded when the config directory has no `init.lisp`
- Per-directory: `.lemrc` in the current directory, unless it is the home directory
- Build-time init: `build-init.lisp` in the config directory, loaded when the executable is built

### Config File Format
- Plist of editor settings stored in `settings.sexp` in the config directory; it is read, not evaluated
- A legacy `config.lisp` in the config directory is used instead when it exists
- Reference: `config-plist` in `src/config.lisp`

## 8. Build & Release

### Build System
- ASDF (Another System Definition Facility)
- Qlot for dependency management

### CI/CD Pipeline (.github/workflows/test.yml)
1. Run linting (check for `lem::` internal symbol usage)
2. Build the test image from `docker/Dockerfile.test` (Qlot dependencies, tree-sitter, LSP servers)
3. Run tests via Rove inside that image
4. Run the SDL3 frontend tests (`lem-sdl3/tests`) on Debian 13
5. Build and push Docker image to GHCR (on main branch)

`.github/workflows/ci.yml` builds the Nix packages (`lem-ncurses`, `lem-webview`) on Linux and macOS.

### Test Framework
- Rove test runner
- Test files: `lem-tests.asd`, `extensions/vi-mode/lem-vi-mode.asd`
- `make test` also runs the `lem-transient` and `lem-sdl2/tests` suites

### Build Targets
- Terminal (ncurses)
- SDL2 (graphical)
- Webview (embedded browser)

## 9. Observability

### Logging
- Framework: log4cl
- Default log file: `logs/debug.log` in the Lem home directory, e.g. `~/.lem/logs/debug.log` (`launch` in `src/lem.lisp`, `lem-logdir-pathname` in `src/config.lisp`)
- Configurable via `--log-filename` command-line argument

## 10. Risks & Improvements

### Identified Risks

1. **Thread Safety**: Event queue and buffer modifications may have race conditions in complex scenarios
   - Evidence: `*editor-event-queue*` in `src/event-queue.lisp` is created with `make-concurrent-queue`

2. **Memory Management**: Large file editing may accumulate undo history
   - Evidence: the `edit-history` slot of `buffer` in `src/buffer/internal/buffer.lisp` is an adjustable array

3. **Frontend Coupling**: Interface abstraction requires all frontends to implement many methods
   - Evidence: `src/interface.lisp` defines ~40+ generic functions

4. **LSP Error Handling**: Network failures with language servers may not be gracefully handled
   - Evidence: `with-jsonrpc-error` in `extensions/lsp-mode/lsp-mode.lisp` only turns JSON-RPC callback errors into editor errors

### Improvement Suggestions

1. **Documentation**: Add inline documentation for public APIs and complex algorithms

2. **Test Coverage**: Expand automated tests beyond vi-mode

3. **Plugin System**: Formalize extension API with versioning

4. **Performance**: Profile and optimize syntax highlighting for large files

## 11. Open Questions

1. How is buffer garbage collection handled when buffers are deleted?
2. What is the threading model for LSP async requests and editor thread interaction?
3. How are circular dependencies between extensions prevented?

## 12. References

| File | Description |
|------|-------------|
| `src/lem.lisp` | Main entry point, initialization |
| `src/interface.lisp` | Frontend abstraction layer |
| `src/interp.lisp` | Command loop, error handling |
| `src/event-queue.lisp` | Event queue implementation |
| `src/keymap.lisp` | Key binding system |
| `src/mode.lisp` | Mode system (major/minor) |
| `src/input.lisp` | Input handling |
| `src/config.lisp` | Configuration system |
| `src/buffer/internal/buffer.lisp` | Buffer implementation |
| `frontends/sdl2/main.lisp` | SDL2 frontend |
| `frontends/webview/main.lisp` | Webview frontend |
| `extensions/lsp-mode/lsp-mode.lisp` | LSP integration |
| `lem.asd` | System definition |
| `.github/workflows/test.yml` | CI configuration |
