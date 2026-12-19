# lem-sdl3

Experimental SDL3 frontend for Lem, built on
[cl-sdl3](https://github.com/aiffc/cl-sdl3). It is a port of the SDL2 frontend
(`frontends/sdl2`), which remains the default graphical frontend.

## Install

You need SDL3, SDL3_ttf and SDL3_image (SDL3_mixer is not needed).

### macOS

```shell
$ brew install sdl3 sdl3_ttf sdl3_image
```

### Linux

Use your distribution's SDL3 packages where they exist (for example, on
Debian/Ubuntu releases that ship them: `libsdl3-dev`, `libsdl3-ttf-dev`,
`libsdl3-image-dev`). Otherwise build SDL3, SDL3_ttf and SDL3_image from
source as shared libraries.

### Windows (MSYS2)

```shell
$ pacman -S mingw-w64-x86_64-sdl3 mingw-w64-x86_64-sdl3-ttf mingw-w64-x86_64-sdl3-image
```

## Build

```shell
$ make sdl3
$ ./lem
```

## Launch from a REPL

```shell
$ qlot install
$ qlot exec sbcl
```

```common-lisp
* (ql:quickload :lem-sdl3)
* (lem:lem "-i" "sdl3")
```

## Tests

The tests need the SDL3 libraries but no window:

```common-lisp
* (asdf:test-system "lem-sdl3/tests")
```

## Configuration

The SDL3 frontend reads the same settings as the SDL2 frontend
(`:sdl2-font-size`, `:sdl2-normal-font`, `:sdl2-bold-font`,
`:sdl2-cjk-normal-font`, `:sdl2-cjk-bold-font`, `:sdl2-emoji-font`), so an
existing configuration applies unchanged.

### Fallback fonts

A character the configured fonts lack is drawn with a fallback font instead of
an empty box. The Latin fonts fall back to the CJK font; all text fonts then
fall back to any extra fonts you configure, the system's fonts, and the emoji
font, in that order.

System fonts come from fontconfig (`fc-match -s monospace`) on Linux and from a
fixed list of fonts shipped with the OS on macOS (Menlo, Apple Symbols, Arial
Unicode, STIX) and Windows (Consolas, Segoe UI Symbol, Segoe UI, Nirmala UI,
Ebrima, Cambria).

Two settings control this:

- `:sdl3-fallback-fonts`: a list of extra font files, tried before the
  system's.
- `:sdl3-system-fallback-fonts`: set to `nil` to not use system fonts.

For example, in `$HOME/.lem/init.lisp`:

```common-lisp
#+lem-sdl3
(setf (lem:config :sdl3-fallback-fonts)
      '("/usr/share/fonts/truetype/noto/NotoSansSymbols2-Regular.ttf"))
```

Like the other font settings, these are read when the display is created, so a
change takes effect the next time Lem starts (`lem:config` saves it).

Scripts that need shaping (for example Devanagari or Tamil) show every
character, but Lem draws one character per cell, so combining marks are not
joined.

### Cursor blinking

The cursor blinks while Lem waits for input and the window has focus. Typing
or running any other command shows it again. After 10 blinks with no input,
it stays shown so an idle editor stops redrawing. Three variables control
blinking:

- `lem-sdl3/cursor-blink:*cursor-blink*`: set to `nil` to stop the cursor
  blinking.
- `lem-sdl3/cursor-blink:*cursor-blink-interval*`: how long, in milliseconds,
  the cursor stays shown, and then hidden (default 500).
- `lem-sdl3/cursor-blink:*cursor-blinks*`: how many blinks after the last input
  (default 10), or `nil` to blink without end.

For example, in `$HOME/.lem/init.lisp`:

```common-lisp
#+lem-sdl3
(setf lem-sdl3/cursor-blink:*cursor-blinks* nil)
```

### Keyboard layout (Windows / macOS)

If your keyboard is a JIS layout, put the following in `$HOME/.lem/init.lisp`:

```common-lisp
#+lem-sdl3
(lem-sdl3:set-keyboard-layout :jis)
```

## Notes

- cl-sdl3 always loads SDL3_mixer. Lem does not use audio, so
  `lem-sdl3.asd` lets loading continue when SDL3_mixer is missing (see the
  comment at the top of that file).
- The window's app ID (X11 `WM_CLASS`, Wayland `app_id`) is `lem`.

## UI chrome

The SDL3 frontend can draw UI chrome in pixels around the editor: bands
along the edges of the window that the editor's cells make room for, and
modal dialogs over it.

### Turning chrome on and off

All of the chrome below is shown at startup. Each element has a command
that shows or hides it while Lem runs, and a config key that is read at
startup. To start without an element, set its key to `nil` in your init
file:

```common-lisp
(setf (lem:config :sdl3-minimap) nil)
```

| Element | Command | Config key |
|---|---|---|
| Title bar | `sdl3-toggle-titlebar` | `:sdl3-titlebar` |
| Pane tabs | `sdl3-toggle-tabbar` | `:sdl3-tabbar` |
| Pane toolbar | `sdl3-toggle-toolbar` | `:sdl3-toolbar` |
| Diff gutter | `sdl3-toggle-gutter` | `:sdl3-gutter` |
| Scrollbars | `sdl3-toggle-scrollbars` | `:sdl3-scrollbars` |
| Minimap | `sdl3-toggle-minimap` | `:sdl3-minimap` |
| Status bar | `sdl3-toggle-statusbar` | `:sdl3-statusbar` |
| Modeline | `sdl3-toggle-chrome-modeline` | `:sdl3-modeline`: `:merged` (default), `:chrome` or `:text` |
| Popovers | `sdl3-toggle-chrome-popups` | `:sdl3-popups` |
| Dashboard window | `sdl3-toggle-welcome-window` | `:sdl3-welcome-window` |
| Line numbers | `toggle-line-numbers` | `:sdl3-line-numbers` |
| Indent guides | `sdl3-toggle-indent-guides` | `:sdl3-indent-guides` |
| Project panel | `sdl3-toggle-panel` `project` | `:sdl3-project-panel` |

The scrollbars stay on while the minimap is on, since it is drawn beside
them.

On macOS the title bar takes the place of the window's own, as Zed's does:
the window controls sit at its left end, and dragging it moves the window.
With the title bar hidden, the window gets its own title bar back.
Line numbers and the current line's band are styled after the theme
unless you set `highlight-line-color` yourself; Lem's frame tab bar
(frame-multiplexer) is hidden while there is only one frame.

### Pane headers

Each pane (each window you split the editor into) has a header of its own,
as in Zed: its tabs, and under them its toolbar. The header takes whole
rows of text at the top of the pane.

### Toolbar

`M-x sdl3-toggle-toolbar` shows or hides the toolbar in each pane's header,
after Zed's: breadcrumbs at the left, the path of the pane's file in its
project (click it to find a file in the project) and the definition its
cursor is in (click it to go to another), and quick-action buttons at the
right, which act on that pane. Resting the pointer on a button shows its
name and key binding.

The quick actions are `lem-sdl3/ui-toolbar:*toolbar-items*`: each is a
[Font Awesome 4](https://fontawesome.com/v4/icons/) code point, a label (its
tooltip) and a command, or `:separator` for a divider. The definitions come
from Lem's detective, in modes that tell it how to find them.

### Title bar

`M-x sdl3-toggle-titlebar` shows or hides a title bar above the rest of the
chrome, after Zed's: the current project's name (click it to switch
projects), its Git branch (click it for `legit-status`) and your avatar.
The window's own title bar keeps the window controls.

### Tabs

`M-x sdl3-toggle-tabbar` shows or hides the tabs in each pane's header,
after Zed's: a tab for each file you open in that pane, in the order you
opened them there, with its icon, its name colored by its Git status, and a
close button (a dot while it's modified). A new split starts with the tab
it was split from. The tab the pane shows joins the editor below it, and is
brightest in the pane you're in; it's scrolled into view when the tabs
don't fit, and the wheel scrolls them.

Closing a tab closes it in its pane, which shows the tab next to it, or
closes if it was the pane's last. The buffer is killed once no pane has a
tab for it. The arrows go back (`sdl3-go-back`) and forward
(`sdl3-go-forward`) through the pane's own history: the files it showed and
the places you jumped from in it.

### Diff gutter

`M-x sdl3-toggle-gutter` draws Git diff bars along the left edge of each
window, after Zed's gutter: green beside lines added since `HEAD`, yellow
beside lines changed, and a red wedge where lines were removed. They follow
the buffer as you edit it, before you save. Lem's own gutter (`line-numbers-mode`) is
unchanged.

### Scrollbars and minimap

`M-x sdl3-toggle-scrollbars` shows a thin scrollbar over the right edge of
each window, after Zed's. Its track marks the cursor, the search's matches
and the lines changed since Git's `HEAD` (green added, yellow changed, red
removed). Drag the thumb, or click the track to jump there.
`M-x sdl3-toggle-minimap` adds a minimap beside each scrollbar: a sketch of
the buffer's lines with the part the window shows highlighted, which you
can drag too. They lie over the window's rightmost columns.

### Status bar

`M-x sdl3-toggle-statusbar` shows or hides a status bar along the bottom of
the window, after Zed's: the cursor's line and column (click it to go to a
line), the indentation, line endings, encoding and major mode. Add your own
items to `lem-sdl3/ui-statusbar:*statusbar-items*`.

### Modeline

As in Zed, windows have no modeline of their own: the status bar shows the
current window's modeline elements (the minor modes, the REPL's package and
connection, and those extensions add), between the panel buttons and its
own items. It leaves out what the rest of the chrome shows already: the
buffer's name (the tab and the breadcrumbs), its major mode and the cursor's
position (the status bar's own items), the scroll position (the scrollbar)
and whether it is modified (the tab); a read-only buffer still gets a lock.
While a prompt is open, the status bar tells of the window it was opened
from. Windows one above the other are divided by a hairline, which you drag
to resize them.

To give each window its modeline back, set `:sdl3-modeline` to `:chrome` or
`:text` and restart Lem; hiding the status bar at startup
(`:sdl3-statusbar` `nil`) does too. The choice is made when Lem starts, as
each window is made with or without a modeline row.

With `:chrome`, each window's modeline is drawn as chrome: a flat bar under a hairline, in
the UI font. It keeps the colors of Lem's modeline attributes (`modeline`,
`modeline-inactive`, `modeline-name-attribute` and the others, and those an
extension gives its elements), so a theme colors it as it colors the text
modeline; an element with a background of its own, such as the scroll
position, is drawn as a rounded badge. It shows what Lem's modeline would
(`modeline-format`, the window's own format and the status lists), so
extensions that add to the modeline show up in it too, and dragging it still
resizes the window. `M-x sdl3-toggle-chrome-modeline` switches between it and
Lem's text modeline, which `:text` starts with.

### Popovers

The M-x prompt, completion and context menus, and messages are drawn as
Zed draws its popovers: a rounded panel a shade lighter than the editor,
with a hairline outline and a soft shadow. A prompt's completion list hangs
from the prompt in the same panel, under a hairline, as Zed's command
palette. The menus' selected row takes the chrome's colours unless a theme
or your init file gives `lem/popup-menu:popup-menu-attribute` its own. Side
windows keep their own look. `M-x sdl3-toggle-chrome-popups` switches back
to Lem's boxes.

### Dashboard

The dashboard opens in a window of its own, "Welcome to Lem", with the
system's title bar and buttons, drawn as Zed draws its welcome page: a
centered column with the splash and the working directory, then the recent
projects and files, the commands (under "Get Started") and the links, each
under a heading with a hairline, and the footer's message. Each item is a
row that lights up under the pointer, with its key at the right, and a long
path is shortened from the left. On macOS its title bar is drawn in the
chrome's colour, as the editor's is, with the window controls over it. The
window opens as tall as its content,
within the screen, and scrolls with the wheel when it is made smaller.

The row the keyboard is on is the selected one: `n`/`p`, `j`/`k`, the
arrows and `Tab`/`S-Tab` move from item to item, `r` and `f` go to the
recent projects and files, Return or a click runs the selected item, and an
item's key runs it. Escape or the close button closes the window.

At startup, the welcome window stands in for the editor's window, which
opens once an item is run (other than a link) or the welcome window is
closed. `M-x open-dashboard` opens it again beside the editor.

It is drawn from the dashboard's own layout, so one you set with
`lem-dashboard:set-dashboard` shows too, unless it has an item of your own
kind, which the window cannot draw: then the text dashboard is shown.
`M-x sdl3-toggle-welcome-window` switches to the text dashboard.

### Docks and panels

The status bar has a button for each of Zed's dock panels; click one to
open or close it:

- **Project**: a tree of the project's files, revealing the current one;
  click a folder to open it, a file to visit it.
- **Outline**: the current buffer's definitions, as Lem's detective finds
  them; click one to go to it.
- **Git**: the files changed since `HEAD`; click one to visit it.
- **Terminal** and **Agent** run `terminal` and `claude-code`, which show
  buffers of their own.

The project, outline and Git panels share the left dock, one at a time.
Drag a dock's inner edge to resize it. `M-x sdl3-toggle-panel` toggles one
by name. Add your own with `lem-sdl3/ui-dock:register-panel` and a method on
`build-panel`.

### Building chrome

- `lem-sdl3/ui-layout` lays out a tree of elements: rows and columns sized
  to fit, fixed, as a percentage, or to grow, with padding, gaps,
  alignment, rounded corners, borders, clipping and floating elements.
- `lem-sdl3/ui-surface:ui-surface` is a band of chrome built from elements
  each frame, with hover, press and click.
- `lem-sdl3/ui-dialog:show-dialog` shows a modal dialog and returns the value
  it is closed with. Tab moves the focus, Return clicks, Escape and C-g
  cancel, and `text-field` elements take typing.

- `lem-sdl3/ui-theme` has the colors the chrome derives from the theme, and
  Zed-style ghost buttons, dividers and hairlines.
- `lem-sdl3/ui-tooltip:tooltip-surface` is a `ui-surface` whose elements
  show tooltips; a method on `element-tooltip` gives their text.
