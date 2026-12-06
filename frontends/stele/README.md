# lem-stele

Experimental frontend that draws Lem with [Clairn](https://github.com/cxxxr/clairn),
a web browser written in Common Lisp, in a window of **Stele**, Clairn's GUI
framework (`stele/ui`).

The window is a Stele application whose page has a widget for each of Lem's
windows (the tiled ones, the header and the floating ones). Each widget is an
element of its own, placed where its window is, and is a Clairn *native
element*: a Lisp object paints its picture and receives the keys, text, input
method and mouse events over it. The bar of each window's modeline is a widget
of its own too, above the windows, so that the page casts its shadow (CSS
`box-shadow`) on the window below it. Below the widgets, a background element as
large as the page paints the display's background, measures the display and
takes the keys when no widget has them. Lem lays the display out in cells, as
it does for a terminal (`lem-if:get-char-width` is 1), and the screen turns the
cells into pixels with a monospace font.

## Requirements

- A checkout of Clairn. By default it is looked for in `~/src/clairn`; set
  `CLAIRN` to its directory otherwise.
- What Clairn needs on SBCL: SDL3, SDL3_image, FreeType, HarfBuzz, fontconfig,
  OpenSSL and zlib (see Clairn's `docs/stele-setup.md`).
- Linux. Clairn's SBCL backend is tested on Linux (x86-64) and macOS (arm64).

## Build

```shell
$ make stele            # or CLAIRN=/path/to/clairn make stele
$ ./lem
```

## Launch from a REPL

```lisp
(push #p"~/src/clairn/" asdf:*central-registry*)
(ql:quickload :lem-stele)
(lem:lem)
```

The window runs on the main thread (as Clairn needs on Wayland and macOS);
from a REPL that is not on the main thread, `lem:lem` asks the main thread to
open it.

## Configuration

| Key in Lem's config | Meaning |
|---|---|
| `:stele-font-family` | The font family (default: the system's monospace) |
| `:stele-font-size` | The font size in px (default: 15) |
| `:stele-line-spacing` | The height of a row, in heights of the font's line (default: 1.1) |
| `:stele-variable-font-family` | The proportional font of `variable-pitch-mode` (default: the system's sans-serif) |

`M-x font-size-increase`, `font-size-decrease` and `font-size-set` change the
size and save it.

## Files

| File | Contents |
|---|---|
| `stele.lisp` | The implementation class `stele` and the `lem-if:*` methods; opens the window |
| `screen.lisp` | The widgets and the background: their places on the page, painting, the window's events as Lem's |
| `view.lisp` | Views: Lem's drawing objects as runs of cells, drawn on the editor thread |
| `keyboard.lisp` | Clairn's key events as Lem's keys |
| `cursor-blink.lisp` | The cursor's blink while the editor waits for input |
| `markdown.lisp` | `markdown-live-mode`: Markdown drawn as it reads (see below) |
| `dashboard.lisp` | The image of the dashboard's splash: Lem's logo in place of its ASCII art |

Lem's icons (the file icons of the filer and of directory mode) are drawn with
the icon fonts of the SDL3 frontend: the system loads its table of icons
(`../sdl3/icon.lisp`) and the screen gives Clairn its font files
(`../sdl3/resources/fonts/`).

Two threads share the work. Lem's editor thread draws the rows of the views and,
at each `lem-if:update-display`, publishes a frame, which is never changed after.
The window's thread takes the latest frame: it sets the layout, the Stele state
of which widgets there are and where, and paints again only the widgets whose
window shows something new. The editor thread hands it the frame by posting a
function to Clairn's event loop.

## Testing

```lisp
(asdf:test-system "lem-stele")
```

Clairn's `CLAIRN_WINDOW_TEST` drives a real window with synthesized SDL events,
for example:

```shell
$ CLAIRN_WINDOW_TEST="wait 3000;text hello;key x ctrl;text 3;wait 500;shot /tmp/lem.png;close" ./lem
```

## HTML buffers, the color picker

A window whose buffer is an HTML buffer (`lem:html-buffer`; opening an image
file makes one) shows its page in an iframe over its rows, and `lem:js-eval`
runs scripts in it. The mouse and the keys stay the editor's: the page is not
interactive. Local files are `file:` URLs.

Clicking a color with `color-preview` asks for a color in a dialog of the page.

## Larger text, images among the text

Text whose attribute has `:scale` in its plist (`(lem:make-attribute :plist
'(:scale 1.6))`) is drawn that much larger, and its row is as many rows high
as it needs: it covers the rows under it. An image object (`image-object`)
whose attribute has `:image` (a `lem-stele/view:image`, from
`lem-stele:load-image`), `:width` and `:height` (in cells) is drawn in those
cells. Italic and strikethrough attributes are drawn too.

## Markdown live mode

`markdown-live-mode` (a minor mode, on in each Markdown buffer by default:
`lem-stele/markdown:*markdown-live-by-default*`) draws Markdown as it reads:
headings larger, emphasis, code and links styled with their marks hidden
(shown on the line of the cursor), lists with bullets, task boxes, quotes,
rules, tables with their columns aligned, code blocks on their background,
and images under their line: files and http(s) URLs. Opening a file then
makes requests to the hosts its images name: set
`lem-stele/markdown:*markdown-remote-images*` to NIL to load only local
files. Only the lines the windows show are decorated, again when they
change.

| Key | Command |
|---|---|
| `Tab` | Fold or unfold the section of the heading (else indent) |
| `Shift-Tab` | Cycle the folds of the buffer: outline, headings, all |
| `C-c C-t` | Check or uncheck the task of the line |
| `C-l` | Recenter |

A click lands on the character drawn there: the mode answers
`lem-if:point-at-window-position`, as Lem cannot count the cells of hidden
marks and taller rows.

## Not supported yet

Interacting with the pages of HTML buffers.
