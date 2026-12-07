# Golden grid format `vis-tui-grid/1`

One JSON file per captured screen or component paint, under `golden/<slice>/<id>.json`.

```json
{
  "format": "vis-tui-grid/1",
  "id": "activity-shell/row-3",
  "cols": 6,
  "rows": 1,
  "theme": "dark",
  "source": {"renderer": "transcript/activity", "input": "contract/fixtures/activity-shell.json#3"},
  "styles": [{"fg": "#c9d1d9", "bg": "#0d1117"}, {"fg": "#58a6ff", "bg": "#0d1117", "bold": true}],
  "lines": [[["$ ls", 1], ["  ", 0]]]
}
```

- `lines` has `rows` rows. A row is a list of runs `[text, style-index]`. The display width of all runs of a
  row is exactly `cols`.
- A wide character (display width 2) is in its run once. Its second cell is not written.
- A style has `fg` and `bg` as `"#rrggbb"`, `"default"` or `"ansi:N"` (N = 0..255), and the flags
  `bold`, `italic`, `underline`, `reverse`, `dim`, `strike`, `blink`. A missing flag is false. A REVERSE cell
  keeps `reverse: true` and its colors are not swapped.
- An optional `palette` maps theme roles to concrete colors. Use it to look up
  roles when you paint the same input.
- `source.input` names the input file (a `contract/` fixture, or a file under
  `golden/<slice>/inputs/`) and the part of it, so the test reads the same input.
- A golden grid is the reviewed contract of a screen. A test compares a `ratatui::buffer::Buffer`
  to it with `vis_tui_grid::assert_grid`. A failure prints a text diff and writes a side-by-side PNG to
  `target/grid-diff/<id>.png`.


## Compare

Run `cargo test --locked -p vis-tui -p vis-tui-text -p vis-tui-syntax -p vis-tui-mermaid` from the
repository root to compare the paint with the checked-in golden grids. The syntax and text source
fixtures are under `fixtures/`. See `golden/mermaid/NOTES.md` for the full Mermaid corpus.
A change to a golden grid needs review: attach the changed PNGs.

The live view patch inputs are the accepted patches for the shared
`contract/fixtures/live-view-checks.json` cases. The TUI applies the accepted patch,
not the raw owner operation. This keeps owner identity and draft rules in
the gateway.

In a test, paint the same input into a buffer and call
`vis_tui_grid::assert_grid(&buffer, path)`. A failed comparison marks the
changed columns in the text output. The PNG has the golden grid, the actual
paint, and a mask from left to right. Red cells differ. Set `VIS_TUI_GRID_PNG=1` to
write the PNG after a match too. Use `CARGO_TARGET_DIR` to set the output
directory instead of `target`.

Set `VIS_TUI_GRID_UPDATE=1` to write the actual paint over each golden grid
that differs. The id, source and palette stay. Do not edit a grid by hand.
Review the changed grids and their PNGs before a commit.

The PNG uses Noto Sans Mono for review. A character absent from that font
uses the replacement glyph. The cell comparison still uses the original
character, colors and flags. The PNG does not test terminal font shaping.
