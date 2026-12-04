# lem-stele

Experimental frontend that draws Lem with [Clairn](https://github.com/cxxxr/clairn),
a web browser written in Common Lisp, in a window of **Stele**, Clairn's GUI
framework (`stele/ui`).

The window is a Stele application whose page has a single element. That
element is a Clairn *native element*: a Lisp object paints its picture and
receives the window's keys, text, input method and mouse events. Lem lays the
display out in cells, as it does for a terminal (`lem-if:get-char-width` is 1),
and the screen turns the cells into pixels with a monospace font.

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

`M-x font-size-increase`, `font-size-decrease` and `font-size-set` change the
size and save it.

## Files

| File | Contents |
|---|---|
| `stele.lisp` | The implementation class `stele` and the `lem-if:*` methods; opens the window |
| `screen.lisp` | The native element: paints frames, turns the window's events into Lem's |
| `view.lisp` | Views: Lem's drawing objects as runs of cells, drawn on the editor thread |
| `keyboard.lisp` | Clairn's key events as Lem's keys |

Two threads share the work. Lem's editor thread draws the rows of the views and,
at each `lem-if:update-display`, publishes a frame, which is never changed after.
The window's thread paints the latest frame. The editor thread asks it to paint
by posting a function to Clairn's event loop.

## Testing

```lisp
(asdf:test-system "lem-stele")
```

Clairn's `CLAIRN_WINDOW_TEST` drives a real window with synthesized SDL events,
for example:

```shell
$ CLAIRN_WINDOW_TEST="wait 3000;text hello;key x ctrl;text 3;wait 500;shot /tmp/lem.png;close" ./lem
```

## Not supported yet

Images in buffers, icon fonts, proportional text (`variable-text-object`),
HTML buffers, the color picker, and the cursor's blinking.
