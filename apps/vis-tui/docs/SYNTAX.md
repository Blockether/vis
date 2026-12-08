# Syntax colors

Use `vis_tui_syntax::highlight` to add SGR foreground codes to tool code and
code fences. Pass its output to the ANSI painter. Do not select terminal ANSI
colors directly: the painter uses the active Vis theme. Unsupported fence
languages and text with ESC are not changed.

`paint_spans` gives the colored spans for both lexers. `python_tokens` also
returns the Python lexical kind and classification before SGR runs are joined.
Offsets in both APIs are UTF-16 code units. These APIs do not measure terminal
columns or wrap lines.

The Clojure lexer can put an SGR between the two halves of a surrogate pair
after a backslash. `highlight_utf16` preserves those code units exactly.
`highlight` uses U+FFFD for each lone surrogate in its UTF-8 output. Python
replacement fields have a fixed depth limit of 256. Above this limit the
source stays plain.

This crate does not format Python.

## Syntax tests

The tests use source files in `fixtures/syntax/inputs/`. They check token
roles, UTF-16 span bounds and source text after SGR removal.

From the repository root, run these commands.

```sh
CARGO_INCREMENTAL=0 cargo test --locked -j2 -p vis-tui-syntax
CARGO_INCREMENTAL=0 cargo test --locked -j2 --release -p vis-tui-syntax --test highlight benchmark -- --ignored --nocapture
```

Each benchmark loads the inputs once and warms up before it
measures ANSI generation. The measurement does not include paint, process
startup or file I/O.

## Input sources

The corpus inputs are data and are not run as code. The Python and Clojure
inputs are excerpts of real source files. `release-checksums` is an excerpt of
a release script.

The `reader`, `streaming`, `precolored`, `plain` and `stress` cases cover partial
input, read markers, Unicode names and escapes, CRLF, existing SGR, unknown
languages, and long lines.
