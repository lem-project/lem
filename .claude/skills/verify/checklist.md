# Verification checklist

Each item has a **trigger** you can see in a diff, a **check** to run when the
trigger matches, and the **origin**: the change or review that taught it.
Read the diff, then run only the items whose trigger matches (usually a few).

Add an item when a bug got past verification or review and the diff that caused
it shows a pattern you could spot next time. Remove items that stop catching
anything. Keep the list short enough to read before each commit.

## Buffers and frames

### Code that offers buffers to choose from
- **Trigger:** a new or changed use of `(buffer-list)` to pick, list, cycle or
  complete buffers (not to look one up by name or file); `bury-buffer`'s return
  value used as the next buffer.
- **Check:** offer `(frame-buffer-list)` instead, so that each frame-multiplexer
  tab only offers its own buffers. With two tabs (`C-z c`), each visiting a
  different file, use the command in one tab and see that the other tab's
  buffer does not come up (and does not appear in that tab afterwards).
- **Origin:** cxxxr/lem#55 (workspace buffers); its review found `quit-window`
  still taking the next buffer from the whole list.

### Killing or deleting buffers
- **Trigger:** changes to `delete-buffer`, `kill-buffer`,
  `strip-buffer-from-frame-windows`, `kill-buffer-hook`, or to what a window
  shows after its buffer goes away.
- **Check:** the cases the review of #55 found: the only buffer of the editor
  (`delete-buffer` directly, the command guards it); the last buffer of a
  frame-multiplexer tab; a buffer shown in two windows (`C-x 2`); a buffer
  shown in a hidden tab (`C-z c`, open it, `C-z p`), in a side window
  (`M-x filer`) or in a floating window (a popup).
- **Origin:** cxxxr/lem#55.

## Tests

### Tests with the fake interface
- **Trigger:** a new or changed test using `with-fake-interface`, especially
  one that kills buffers or creates frames.
- **Check:** run the test package alone **and** inside the whole `lem-tests`
  run. `with-fake-interface` gives each use its own frames and current buffer
  (since cxxxr/lem#63), so the test need not bind them, but the buffer list
  is still shared: buffers made by earlier tests (and not deleted) are in
  `(buffer-list)`, and `other-buffer`, `bury-buffer` or a kill can pick one.
  A test that depends on which buffers exist wraps its body in
  `(with-current-buffers () ...)`, which starts from an empty list and puts
  the old one back afterwards, as `tests/listener-mode.lisp` does.
  The typeout window (`pop-up-typeout-window`, `*EDITOR ERROR*`) is per use
  too (since the follow-up of cxxxr/lem#69); other globals of lem-core that
  keep a window or a buffer are not, and a test that leaves one set breaks
  the next test, often in CI only: passing locally proves little here.
- **Origin:** cxxxr/lem#55 (a test passed alone and failed in the suite);
  cxxxr/lem#63 (frames and the current buffer per use); cxxxr/lem#69 (a test
  with two popups failed in CI only).

### A test for a bug fix
- **Trigger:** a fix with a new regression test.
- **Check:** run the new test against the code before the fix
  (`verify worktree REV`, see SKILL.md) and see it fail for the reason of the
  bug, then pass with the fix.
- **Origin:** cxxxr/lem#55 (follow-up fix commit).

### Tests that look up ASDF systems
- **Trigger:** a new or changed test that calls `asdf:find-system`,
  `asdf:locate-system` or loads a system it expects to find (or not).
- **Check:** run it inside an ASDF session too, as `make test` and CI run
  `lem-tests` (`asdf:test-system`): `(asdf::with-asdf-session (:override t)
  (rove:run-suite :PACKAGE))`. `verify tests` runs Rove outside any session.
  Inside one, ASDF remembers a system it did not find for the rest of the
  session, so a test that looks one up, adds it, and looks again sees it
  missing.
- **Origin:** #2653 (its test passed under `verify tests` and failed in CI).

## Timers

### The timer manager
- **Trigger:** changes to `*timer-manager*`, `with-timer-manager`,
  `set-global-timer-manager`, `run-editor-thread`, or a test that sets the
  global timer manager.
- **Check:** in the ncurses Lem, `M-x start-lisp-repl` (a self connection, its
  threads made by micros) and start a timer from the REPL, and from a thread
  that `(lem:send-event (lambda () (bt2:make-thread ...)))` makes: both must
  fire in the `editor` thread, also after a `with-timer-manager` in the REPL.
  Load `lem-tests` in that REPL, start a repeating timer from the editor
  (`send-event`) whose function starts a new one-shot timer that records the
  thread it runs in (a timer keeps the manager it was started with, so only
  timers started while the tests run show a replaced global manager), run
  `lem-tests/timer` with `rove:*report-stream*` bound to a string stream, and
  see that the one-shot timers ran only in the `editor` thread.
- **Origin:** cxxxr/lem#83 (a test's manager kept after `with-timer-manager`;
  review rounds found an unbound manager, nested bindings, a thread
  of the editor keeping an old editor's manager, tests replacing the global).

## Errors and backtraces

### Backtraces and messages that are stored
- **Trigger:** a change that saves a printed backtrace or an error message to a
  file or sends it out (incidents, logs, `*error-report-hook*`), or that
  changes how `lem/common/backtrace` prints frames.
- **Check:** signal an error from a frame whose arguments are a string of more
  than 200 characters on several lines (with double quotes and lines such as
  `12: (` in it), a structure with such a string in a slot, and a message of
  more than 100,000 characters. See that each is cut, that the frames after
  it are still there one per line, and that printing does not exhaust the
  stack.
- **Origin:** cxxxr/lem#69, review rounds 1-2 (multi-line strings split
  frames; cutting the printed backtrace lost frames).

## Display

### YAML highlighting without tree-sitter
- **Trigger:** changes to the YAML tmlanguage, especially mapping-key rules.
- **Check:** disable tree-sitter for the buffer and scan a line containing a
  long whitespace run with no following separator. Compare scan times as the
  run grows, and check keys with internal spaces, padding before `:', and
  block scalars still receive the right attributes.
- **Origin:** #2558 (mapping-key regex backtracked quadratically).

### Window sizes
- **Trigger:** changes to window layout, `adjust-all-window-size`,
  `balance-windows`, side windows, or code run on a display resize.
- **Check:** split windows unevenly, then resize the terminal a few times
  (`tmux -L lem-verify resize-window -x 80 -y 24`, then back) and see that the
  windows keep their shares and side windows stay on the screen.
- **Origin:** cxxxr/lem#47, cxxxr/lem#48.

### Lines with hidden text
- **Trigger:** changes to line rendering, `:invisible` overlays, folding, or
  wrapped lines.
- **Check:** with long wrapped lines and hidden text (a fold with `C-c Tab`,
  Markdown with marks hidden), scroll so that a window begins in the middle of
  a wrapped line, and see that redisplay signals no error.
- **Origin:** cxxxr/lem#46 ("The value 108 is not of type (INTEGER 0 101)" at
  each redisplay), cxxxr/lem#36.

## The verify skill

### Loading code in the verify scripts
- **Trigger:** changes to how `.claude/skills/verify/lisp/*.lisp` load systems
  or files (`ql:quickload`, `asdf:load-system`, `asdf:load-asd`,
  `*compile-file-failure-behaviour*`, what is loaded after `compile-file`).
- **Check:** with throwaway edits, see that each run ends in its own last line
  (`N warnings`, then `N in scripts/ not checked` when scripts changed, or
  `VERIFY: tests ...`) with exit status 1, not a backtrace,
  and names the file: unbalanced parentheses in a `src/` file, a top-level
  `(error ...)`, a form the compiler catches as an error (`(let ((1 2)) nil)`)
  in a `src/` and in a `tests/` file. After `verify compile` of such a file,
  `verify tests` must fail too (no fasl of the failed file is left in the
  cache). A broken `.asd` (`:defsystem-depends-on` a missing system) in a
  directory between a file and its system's `.asd` is noted, and the file is
  still compiled in its system; but when the system above is a
  package-inferred-system (`contrib/ollama/sub/`), the file fails, as the
  broken `.asd` may be its own. With changed files of two systems that depend
  on a broken one (a new `contrib/ollama/a.lisp` with a top-level error, and
  `b.lisp` and `c.lisp` that use it), the error is printed once and the
  other files say `(X did not)`. With cl-migemo missing,
  `contrib/migemo/main.lisp` prints `System "cl-migemo" not found`; a new
  `contrib/migemo/x.lisp` and `y.lisp` that use `lem-migemo/main` (main.lisp
  as a system of its own, without cl-migemo): x prints
  `FAILED to load lem-migemo/x: COMPILE-FILE-ERROR ...` and
  `in contrib/migemo/main.lisp`, y says `(lem-migemo/main did not)`. A
  missing sibling of a component (`(:file "b" :depends-on ("a"))` in a
  throwaway `.asd`) is not taken as a failed system `a`. Revert the edits
  afterwards.
- **Origin:** the reviews of cxxxr/lem#62 (`verify compile` ended in a
  backtrace on a load error, and left fasls of failed files that later runs
  took as up to date); cxxxr/lem#70 and #75 (a failed dependency loaded again
  for each changed file); cxxxr/lem#77 (a missing sibling component taken as a
  failed system).

## Terminal

### Scrolling a terminal buffer
- **Trigger:** changes to `extensions/terminal/` (`execute` of `terminal-mode`,
  scrollback, copy mode, rendering) or to `*bypass-commands*`.
- **Check:** with output still coming (a loop printing a character every 0.1 s,
  as Claude Code's spinner does), turn the mouse wheel up and down and see that
  the history stays shown, that the wheel down to the bottom shows the whole
  screen again, and that typing returns to it. The wheel runs `scroll-down` by
  a negative count from inside `<mouse-event>`, so `M-x scroll-up` passing is
  not enough. `$V build` does not build `terminal.so`: run `make terminal-lib
  LISP="sbcl --non-interactive --load .qlot/setup.lisp"` first. tmux cannot
  send the ncurses Lem a wheel; bind a key in `*terminal-mode-keymap*` (and
  `*bypass-commands*`) in `init.lisp` that calls `lem:receive-mouse-wheel`.
- **Origin:** the wheel could not scroll Claude Code's output in `M-x terminal`.

### Scrolling wide characters into the terminal history
- **Trigger:** changes to `extensions/terminal/terminal.c` or to how scrollback
  lines are made.
- **Check:** print text with wide characters (e.g. `日本語の行 あいうえお`, and
  `printf 'あb\r \n'` for a space over half a wide character), scroll it into
  the history, and confirm the history shows each line as the screen showed it,
  columns included. Also use a wide terminal to scroll a row containing more
  than 4096 UTF-8 bytes into history (long ASCII, CJK and emoji lines), and
  confirm its final characters are retained. Resize wider and repeat, so the
  extraction buffer must grow after the terminal was created.
- **Origin:** #2522 (wide-character lines were garbled once scrolled into the
  history; the ASCII-only check in "Scrolling a terminal buffer" could not
  catch it); #2524 (fixed-size extraction truncated long lines).

### SDL3 chrome across monitors of different density
- **Trigger:** changes to `frontends/sdl3/ui-*.lisp`, or to how the SDL3
  frontend opens fonts or caches drawn text.
- **Check:** with the title bar, tab bar, toolbar, status bar and the chrome
  modeline shown, move the window from a Retina screen to a standard one
  and back (or call `SDL_SetWindowPosition` onto the other display's
  bounds), and confirm the chrome's text and icons are the editor text's
  size on both, not the previous screen's.
- **Origin:** the chrome's text cache was keyed by font name, so text drawn
  on the Retina screen kept its size, twice too big, on the other monitor.

### The pointer leaving SDL3 chrome
- **Trigger:** a new or changed `surface-mouse-event` method in
  `frontends/sdl3/`.
- **Check:** rest the pointer on the surface, then move it off onto the
  editor, and confirm no error is recorded: `:leave` comes with X, Y and
  BUTTON all NIL, so a method must not read the position before it checks
  the kind.
- **Origin:** moving off the scrollbar or minimap signalled "The value NIL
  is not of type REAL" from `bar-at`.

### The macOS window leaving full screen
- **Trigger:** a change to `frontends/darwin/titlebar.lisp` or to how the
  SDL3 title bar sets up the native window.
- **Check:** with the title bar shown, enter full screen
  (`SDL_SetWindowFullscreen`) and leave it, and confirm the window has one
  title bar, the traffic lights inside the chrome's, not a native one over it.
- **Origin:** macOS gives a window its title bar back when it leaves full
  screen, which left the chrome's title bar under a native one.

### Double-clicking the SDL3 title bar on macOS
- **Trigger:** a change to `frontends/darwin/titlebar.lisp`, to
  `frontends/sdl3/ui-titlebar.lisp` or to how chrome gets mouse presses
  (`chrome-mouse-event`).
- **Check:** with the title bar shown in place of the native one (the
  window's style mask has NSWindowStyleMaskFullSizeContentView), double-click
  an empty part of it and confirm the window zooms (or minimizes, as System
  Settings says), and double-click its project name and confirm it does not.
  With `lem-sdl3::*log-live-resize-timing*` true, confirm each step of the
  zoom's animation is "drawn", as for an Option-click on the green button,
  not shown as the last frame.
  Hold the second press of a double-click on the bar, move the window
  meanwhile (drag it, or `setFrameOrigin:` from a probe on the main
  thread), release, and confirm the window does not zoom.
  Drag the window by the bar, release, and click the bar again at once:
  confirm it does not zoom (SDL counts that click as the second only if
  the drag took less than the double-click time).
  Then double-click the empty bar right after such a drag, and with
  another app frontmost: confirm both zoom.
  Quadruple-click the empty bar: confirm it zooms once, not back again.
- **Origin:** the bar is the window's content, so macOS does not act on a
  double-click there, and Lem did not either: double-clicking it did nothing.
  The first fix zoomed from the editor thread and waited for it, so the
  editor could not draw the animation's steps, which showed the stale frame.
  A review then found that a double-click whose second press drags the
  window could still zoom: the mouse does not move in the window as it
  drags it, and SDL may tell of the move after the release.
  The next found that only the second press was looked at: a drag of the
  window, or a click on a button, followed at once by a click zoomed it.
  Requiring a plain first click for that then broke double-clicks right
  after a drag, which SDL counts as a third press, and ones whose first
  press macOS kept to activate the window.
  Arming that second press alone then zoomed after a click into the editor
  and one on the bar, and the third press of a run, taken as a new first
  click, made a quadruple-click zoom twice. macOS did pass both presses
  with another app frontmost, so a press with none seen before is no
  double-click.
  Quintuple-click it, holding the third press until the zoom ran: confirm
  it zooms once, not back again.
  macOS could tell Lem of a drag by the bar only after Lem queued the zoom,
  which then ran after the drag (#2643): Lem now drags the window itself.
  Drag the window by the empty bar with the real mouse: confirm it follows
  the pointer (Lem starts the drag, `drag-window`, as SDL's view refuses
  macOS's drag while the window is key, `refuse-window-drag`), that a drag
  from the project name does not move it, that it drags in one go from the
  background, that tiling (Fn-Ctrl-arrows, Window > Move & Resize) still
  moves it, and that the welcome window, which macOS still drags, moves
  when dragged by its title bar. An unmovable window (`setMovable:`) broke
  tiling. Synthetic SDL events do not drag: the drag follows the real
  mouse. `[NSApp currentEvent]` is seldom the mouse's when chrome handles
  the motion, so a drag made only from it does nothing (#2643).
  Known limits: after a double-click, a press of
  the same run of SDL's clicks that drags the window does not end the run:
  a double-click right after such a drag, if all of it came within the
  double-click time, does not zoom (#2651).

### SDL3 windows without modelines
- **Trigger:** a change to how windows are laid out or separated when
  `implementation-modeline-per-window-p` is false (`src/frame.lisp`,
  `src/window/`, `frontends/sdl3/view.lisp`), or to the status bar's
  modeline items.
- **Check:** in the SDL3 frontend with the default `:sdl3-modeline`, split
  the window with `C-x 2`, confirm a hairline divides the two and the status
  bar shows the current window's modeline items, then drag the divider with
  real mouse events and confirm the windows resize. Split with `C-x 3` too,
  and open a prompt: the status bar keeps telling of the window it came
  from. Start the ncurses frontend and confirm its windows keep a modeline
  each.
- **Origin:** the SDL3 status bar took over the per-window modelines, using
  a core mode (no modeline per window) that had not been used before.

### SDL3 popups over split windows
- **Trigger:** a change to how SDL3 draws floating windows
  (`frontends/sdl3/ui-popups.lisp`, `view.lisp`) or to an overlay surface
  over the editor (gutter, indent guides, scrollbars, minimap).
- **Check:** split with `C-x 3` and `C-x 2`, open M-x with a completion list
  and a popup menu that cross the split, and confirm no window's minimap,
  scrollbar or gutter is drawn over them; click a popup where it covers a
  minimap and confirm the minimap gets no event.
- **Origin:** the chrome's overlays were drawn after the floating windows,
  cutting popups off where they crossed another window's minimap.

### Clicking popups
- **Trigger:** a change to mouse dispatch (`src/mouse.lisp`), to separators
  (`focus-separator-position`) or to how popup menus fill their buffer
  (`src/ext/popup-menu.lisp`).
- **Check:** click an item of a completion list and of a popup menu, one of
  them where the popup covers a modeline or a window divider, and confirm
  the item is chosen and no divider is dragged.  Move the mouse over an
  item, right of its text too, and confirm it is highlighted and that
  Return then chooses it.  Move the mouse off the menu, onto another
  window and onto the SDL3 status bar, and confirm the highlight goes back
  to the item the keyboard chose.
- **Origin:** a press on a popup over a divider started a resize, because
  separators were looked up before floating windows.

### SDL3 dashboard window
- **Trigger:** a change to `extensions/lem-dashboard/` or
  `frontends/sdl3/ui-welcome.lisp`, or to how `frontends/sdl3/main.lisp`
  shows its window or routes events.
- **Check:** start the SDL3 Lem and see only the "Welcome to Lem" window,
  with the whole dashboard in view and the title bar's buttons; move with
  `n`/`p`/`Tab` and the arrows and see the selection follow; press Return
  on a recent file and see the editor's window open on it; reopen it with
  `M-x open-dashboard` and check hover, a click on a command, an item's
  key, Escape and the red close button, each leaving the editor shown;
  toggle `sdl3-toggle-welcome-window` and see the text dashboard, where
  the keys still stop on each item. No new incidents.
- **Origin:** the dashboard as its own window (Zed's welcome page), which
  holds the editor's window back at startup.

### SDL3 pane headers
- **Trigger:** a change to `frontends/sdl3/ui-panes.lisp`,
  `ui-tabbar.lisp` or `ui-toolbar.lisp`, or to how the core places a
  window's view (`window-header-rows`, `window-text-y`).
- **Check:** in the SDL3 Lem, split with `C-x 3` and `C-x 2` and open a
  different file in each pane: each header shows only its pane's tabs, the
  active one whole, brightest in the current pane. Click a tab in another
  pane, its back and forward arrows, and the close button of a tab open in
  two panes (the buffer stays) and of a pane's last tab (the pane closes).
  Click a line of text under a header and see the cursor land on it; open
  a completion and see it under the cursor. Change the font size and see
  the headers keep whole rows. In ncurses, splits are unchanged. No new
  incidents.
- **Origin:** per-pane tab bars, which need rows the core keeps at the top
  of each window.

## Input

### Optional ncurses mouse parser
- **Trigger:** changes to ncurses escape-sequence dispatch or mouse parsing.
- **Check:** in a real ncurses Lem without `lem-mouse-sgr1006`, send SGR
  press, release and wheel reports; the editor must stay alive and preserve
  the following typed key. Also check a partial report and a normal modified
  arrow key, then repeat a mouse event with the optional parser loaded.
- **Origin:** #2560 (an uninstalled optional parser made the input loop exit).
