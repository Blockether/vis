# Text golden corpus

The grids and the helper data are the golden contract of the text layout.
Each grid has the actual theme colors. The answer, ANSI, and table painters
lay out each input at 30, 60, and 100 columns in each of the ten themes.
`cases.json` records the inputs so the Rust tests can replay them.
`git-show.txt` is output from `git show --color=always --format='%C(yellow)%h%Creset %s' --stat=58 --no-ext-diff 432221156`.
The shell fixture supplies real uncolored tool output. The SGR input exercises
more codes than the Git output. `syntax.md` requires the Haskell and Python
highlighters. The golden tests use `vis-tui-syntax` through the
`markdown::Highlighter` trait. The text library can use a plain fallback.
A change to a golden grid needs review.

## Parser and painter rules

Apply these rules before line layout:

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
  Keep each style on the golden cells. See `edges.md` and the rendered
  Markdown AST regression fixture.
- The paragraph optimizer uses display columns. Keep explicit line breaks,
  the list and quote prefixes, and the spaces in inline code. The
  `justify.md` cases test restrained and full justification.

## Checks and timing

Run from the repository root:

```sh
cargo test -p vis-tui-text -p vis-tui-width -- --nocapture
cargo test --release -p vis-tui-text --test goldens time_text_corpus -- --ignored --nocapture
```

The width tests check each non-ASCII scalar against the golden code point
widths. They also check cell width, clipping, wrapping, and tab expansion for
complete strings in the golden corpus. The code point measure does not
determine grapheme boundaries by itself. The tests use the default Unicode
width mode, not the alternate terminal modes.

The timing parses and plans rows at each width. It excludes fixture reads,
process startup, terminal writes, and grid comparison. It is a sample time
for text layout, not a full client benchmark.
