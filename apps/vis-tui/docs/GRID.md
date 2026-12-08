# Render tests and terminal captures

Use the production renderer on `fixtures/` at the required sizes and themes.
Check frame bounds, labels, controls, and specified columns, including chip
positions. Send keys to test state changes. [Renderer setup](ARCHITECTURE.md#screen-tests)

Keep a few inline text snapshots. Compare plain footer and transcript theme rows
with `assert_eq!`. Explain snapshot changes in the commit.

[End-to-end checks for exit status and repeated frames](TUIDIFF.md)

## Capture format

| `vis-tui-grid/1` JSON | Fields |
|---|---|
| Grid | Width, height, theme, source, and rows of styled text |
| Text run | Text and style index |
| PTY cursor | Row, column, and visibility |

[Render the JSON as a PNG](CAPTURE.md#capture-the-full-terminal-for-the-manual)
