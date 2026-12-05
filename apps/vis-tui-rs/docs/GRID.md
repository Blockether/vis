# Golden grid format `vis-tui-grid/1`

One JSON file per captured screen or component paint, under `golden/<slice>/<id>.json`.

```json
{
  "format": "vis-tui-grid/1",
  "id": "activity-shell/row-3",
  "cols": 100,
  "rows": 12,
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
- `source.input` names the input file (a `packages/vis-contract` fixture, or a file under
  `golden/<slice>/inputs/`) and the part of it, so the Rust test reads the same input.
- The Clojure exporter makes the file. The Rust side compares a `ratatui::buffer::Buffer` to it with
  `vis_tui_grid::assert_grid`. A failure prints a text diff and writes a side-by-side PNG to
  `target/grid-diff/<id>.png`.
