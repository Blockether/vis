# Syntax colors

Pass tool code and fences through `vis_tui_syntax::highlight`, then through
the ANSI painter. It maps SGR foreground codes to the active Vis theme.
Unknown languages and text with ESC pass through unchanged.

| API | Output |
|---|---|
| `paint_spans` | Colored spans for both lexers |
| `python_tokens` | Python token kinds and classifications before SGR runs join |
| `highlight_utf16` | Exact code units, even if the Clojure lexer inserts SGR inside a surrogate pair after a backslash |
| `highlight` | UTF-8 output with U+FFFD for each lone surrogate |

Span and token offsets count UTF-16 code units. Handle column measurement,
line wrapping, and Python formatting outside this crate. Python source
stays plain if replacement fields nest more than 256 levels deep.

## Syntax tests

From the repo root, test token roles, UTF-16 span bounds, and source text
after SGR removal.

```sh
CARGO_INCREMENTAL=0 cargo test --locked -j2 -p vis-tui-syntax
CARGO_INCREMENTAL=0 cargo test --locked -j2 --release -p vis-tui-syntax --test highlight benchmark -- --ignored --nocapture
```

After one input load and a warmup, the benchmark times ANSI generation alone.
Paint, startup, and file I/O are outside the timer.

## Input sources

Tests read `fixtures/syntax/inputs/` as data. Python and Clojure cases use
source excerpts. `release-checksums` comes from a release script.

`reader`, `streaming`, `precolored`, `plain`, and `stress` cover partial input,
read markers, Unicode names and escapes, CRLF, SGR, unknown languages, and long lines.
