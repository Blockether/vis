# Golden grid format `vis-tui-grid/1`

One JSON file per captured screen or component paint, under `golden/<slice>/<id>.json`.

```json
{
  "format": "vis-tui-grid/1",
  "id": "activity-shell/row-3",
  "cols": 6,
  "rows": 1,
  "theme": "dark",
  "source": {"renderer": "com.blockether.vis.tui.render/...", "input": "vis-contract/fixtures/activity-shell.json#3"},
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
  roles when you paint the same input in Rust.
- `source.input` names the input file (a `packages/vis-contract` fixture, or a file under
  `golden/<slice>/inputs/`) and the part of it, so the Rust test reads the same input.
- The Clojure exporter makes the file. The Rust side compares a `ratatui::buffer::Buffer` to it with
  `vis_tui_grid::assert_grid`. A failure prints a text diff and writes a side-by-side PNG to
  `target/grid-diff/<id>.png`.


## Export and compare

From `apps/vis-tui-rs`, run `bin/export-goldens`. It finds the exporters on
the Clojure test path and prints the count from each one. An exporter has a
public `export!` function. It takes an output directory and returns a count.

Build the PTY harness first with `cargo build -p tuidiff`. Run
`bin/check-goldens` to export into an empty directory and compare each file
with `golden/`. Run `TZ=Europe/Warsaw bin/check-goldens` to check that the
export does not depend on the caller's time zone. The syntax and text source
fixtures are under `fixtures/` and are copied into each export. The Mermaid
export in this command writes the checked-in smoke set. See
`golden/mermaid/NOTES.md` for the full corpus.

The live view patch inputs come from the engine's accepted patches for the
shared `live-view-checks.json` cases. The engine checks its answer against
each case before it writes the input. The TUI applies the accepted patch,
not the raw owner operation. This keeps owner identity and draft rules in
the engine.

In a Rust test, paint the same input into a buffer and call
`vis_tui_grid::assert_grid(&buffer, path)`. A failed comparison marks the
changed columns in the text output. The PNG has the reference, Rust output,
and a mask from left to right. Red cells differ. Set `VIS_TUI_GRID_PNG=1` to
write the PNG after a match too. Use `CARGO_TARGET_DIR` to set the output
directory instead of `target`.

The PNG uses Noto Sans Mono for review. A character absent from that font
uses the replacement glyph. The cell comparison still uses the original
character, colors and flags. The PNG does not test terminal font shaping.
