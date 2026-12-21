# Building Lem with Miser

For an experimental **Miser** build without extensions, put Lem and its
dependencies in the ASDF source registry. Use
[Miser's library ports](https://github.com/coalton-lang/miser/blob/main/tools/libraries.lisp)
and a `cl-str` that uses `(code-char 12288)` and `(code-char 160)` for the
ideographic and non-breaking spaces. With a Miser release, run:

```sh
miser scripts/build-minimal-build.lisp
```

If you built Miser from source, run `sbcl --script tools/libraries.lisp asdf`
in its checkout first and pass `-l /path/to/miser/build/libraries/miser-asdf/asdf.lisp`
before the Lem script. The resulting `lem` (`lem.exe` on Windows) defaults
to UTF-8 and needs the ncurses shared library at run time. The full extension
bundle still depends on SBCL-specific facilities.
