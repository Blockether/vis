# Text parity corpus

`export!` in `com.blockether.vis.tui.golden.text` writes the grids and the
helper data. Run it from `apps/vis-tui`:

```sh
clojure -X:deps prep
clojure -Sdeps '{:paths ["src" "resources" "test"]}' -M -e \
  "(require 'com.blockether.vis.tui.golden.text) (com.blockether.vis.tui.golden.text/export! \"../vis-tui-rs/golden/text\")"
```

Each grid has the actual theme colors. The exporter uses the answer, ANSI, and
table painters. It lays out the input at 30, 60, and 100 columns in each of the
ten themes. `cases.json` records the inputs so the Rust tests can replay them.
`git-show.txt` is output from `git show --color=always --format='%C(yellow)%h%Creset %s' --stat=58 --no-ext-diff 432221156`.
The shell fixture supplies real uncolored tool output. The SGR input exercises
more codes than the Git output. `syntax.md` requires the Clojure and Python
highlighters. The Rust golden tests use `vis-tui-syntax` through the
`markdown::Highlighter` trait. The text library can use a plain fallback.

## Parser and painter rules

Pulldown-cmark and commonmark-java do not expose the same tree. Apply these
rules before line layout to preserve the reference output:

- A single pair of tildes stays literal. A double pair sets the italic style,
  not the strike style. See `edges.md`.
- The table layout does not use parser column alignment. Permit a table after
  prose without a blank line. See `edges.md`.
- Join the parts of an HTML block and normalize the whitespace. Discard a
  block of only comments. Do not assign a terminal heading style to HTML
  headings. See `edges.md` and the README input.
- A thematic break adds a blank paragraph before blank rows are collapsed.
  See `edges.md`.
- An image uses its title or source URL, not the alt text. See `edges.md`
  and the README input.
- Headings, quotes, and nested lists carry different fill and text roles.
  Keep each style on the reference cells. See `edges.md` and the rendered
  Markdown AST regression fixture.
- The paragraph optimizer uses display columns. Keep explicit line breaks,
  the list and quote prefixes, and the spaces in inline code. The
  `justify.md` cases test restrained and full justification.

## Checks and timing

Run from `apps/vis-tui-rs`:

```sh
cargo test -p vis-tui-text -p vis-tui-width -- --nocapture
cargo test --release -p vis-tui-text --test goldens time_text_corpus -- --ignored --nocapture
```

The width tests check each non-ASCII scalar against the reference code point
measure. They also check cell width, clipping, wrapping, and tab expansion for
complete strings measured by the reference TUI. The code point measure does
not determine grapheme boundaries by itself. The tests use the reference's
default Unicode width mode, not its alternate terminal modes.

For the Clojure timing, use the same test classpath and run this expression:

```clojure
(require 'com.blockether.vis.tui.golden.text)
(com.blockether.vis.tui.golden.text/benchmark! "../vis-tui-rs/golden/text" 15 30)
```

Both timings parse and plan rows at each width. They exclude fixture reads,
process startup, terminal writes, and grid comparison. These are sample times
for text layout, not a full client benchmark.
