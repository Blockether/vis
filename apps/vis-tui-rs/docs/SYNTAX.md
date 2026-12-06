# Syntax colors

Use `vis_tui_syntax::highlight` to add SGR foreground codes to tool code and
code fences. Pass its output to the ANSI painter. Do not select terminal ANSI
colors directly: the painter uses the active Vis theme. Unsupported fence
languages and text with ESC are not changed.

`paint_spans` gives the colored spans for both lexers. `python_tokens` also
returns the Python lexical kind and classification before SGR runs are joined.
Offsets in both APIs are UTF-16 code units, as in the reference code. These APIs
do not measure terminal columns or wrap lines.

The Java Clojure lexer can put an SGR between the two halves of a surrogate
pair after a backslash. `highlight_utf16` preserves those code units exactly.
`highlight` uses U+FFFD for each lone surrogate in its UTF-8 output. Python
replacement fields have a fixed depth limit of 256 in Rust. Above this limit
the source stays plain. Java falls back on a stack overflow, which depends on
the VM's stack and compiler settings.

The Java formatter is not a TUI highlighter. It is called by the engine's
legacy display code, not by the Clojure TUI. This crate does not format Python.

## Reference comparison

From `apps/vis-tui`:

```sh
clojure -X:deps prep
clojure -Sdeps '{:paths ["src" "resources" "test"]}' -M -e \
  '(require (quote com.blockether.vis.tui.golden.syntax)) (com.blockether.vis.tui.golden.syntax/export! "../vis-tui-rs/golden/syntax")'
```

The exporter writes the ANSI text, SGR spans and the foreground and background
of each run. It reads the TUI painter's theme and SGR rules. These runs precede
terminal cell layout. For Python it also reads the reference lexer's token
arrays. Do not edit the output by hand.

Use the same Clojure classpath to call `export-unicode!` with
`"../vis-tui-rs/crates/vis-tui-syntax/src/unicode_ranges.rs"` to update the
Unicode table. Use the GraalVM CE release from `bin/require-graalvm`.

From `apps/vis-tui-rs`:

```sh
cargo test -p vis-tui-syntax -- --nocapture
cargo test --release -p vis-tui-syntax --test golden benchmark -- --ignored --nocapture
```

For the Java comparison, use `benchmark!` in place of `export!`, with `500` as
the last argument. Each test loads the same inputs once and warms up before it
measures ANSI generation. Neither measurement includes paint, JVM startup or
file I/O.

## Input sources

The corpus includes copied files and excerpts from this repository. These
inputs are data and are not run as code.

- `strings`: `test/com/blockether/vis/python/fixtures/format/strings.in.py`.
- `numbers`: `test/com/blockether/vis/python/fixtures/format/numbers.in.py`.
- `matching`: `test/com/blockether/vis/python/fixtures/format/match.in.py`.
- `definitions`: `test/com/blockether/vis/python/fixtures/format/definitions.in.py`.
- `release-checksums`: `bin/release-checksums.py`, lines 1–56.
- `bootstrap`: `test/resources/sdk_bootstrap.py`, lines 1–55.
- `ansi`: `apps/vis-tui/src/com/blockether/vis/tui/ansi.clj`, lines 19–71.
- `theme`: `apps/vis-tui/src/com/blockether/vis/tui/theme.clj`, lines 1–60.
- `code-block-test`: `apps/vis-tui/test/com/blockether/vis/tui/code_block_test.clj`, lines 138–185.
- `markdown-layout`: `apps/vis-tui/src/com/blockether/vis/tui/markdown_layout.clj`, lines 595–655.
- `scene-raster`: `apps/vis-tui/src/com/blockether/vis/tui/scene_raster.clj`, lines 333–380.
- `wire`: `packages/vis-contract/src/com/blockether/vis/contract/wire.clj`, lines 1–52.

The `reader`, `streaming`, `precolored`, `plain` and `stress` cases cover partial
input, read markers, Unicode names and escapes, CRLF, existing SGR, unknown
languages, and long lines.
