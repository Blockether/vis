# Text layout inputs

`cases.json` lists the inputs for the Markdown, ANSI, and table tests.
The tests paint at 30, 60, and 100 columns in each built-in theme.
`git-show.txt` contains the color output from Git. The shell input contains
tool output. `syntax.md` contains highlighted code fences.
`vis-tui-text` uses the syntax crate through the `markdown::Highlighter` trait.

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
  See `edges.md` and the Markdown AST input.
- The paragraph optimizer uses display columns. Keep explicit line breaks,
  the list and quote prefixes, and the spaces in inline code. The
  `justify.md` cases test restrained and full justification.

## Checks and timing

Run from the repository root:

```sh
CARGO_INCREMENTAL=0 cargo test --locked -j2 -p vis-tui-text -p vis-tui-width -- --nocapture
CARGO_INCREMENTAL=0 cargo test --locked -j2 --release -p vis-tui-text --test layout time_text_corpus -- --ignored --nocapture
```

The width tests check each non-ASCII scalar against the expected code point widths. They also check cell width, clipping, wrapping, and tab expansion for
complete strings in the input corpus. The code point measure does not
determine grapheme boundaries by itself. The tests use the default Unicode
width mode, not the alternate terminal modes.

The timing parses and plans rows at each width. It excludes fixture reads,
process startup, and terminal writes. It is a sample time
for text layout, not a full client benchmark.
