# Capture the terminal client

Run these commands from `apps/vis-tui-rs`. The `capture` example is a
development tool. The installed TUI does not include it. Use a new output
directory for review. The command replaces PNGs with the same names.

## Capture documentation panes

```sh
cargo run --locked -p vis-tui --example capture -- docs \
  --theme blockether-light --out "$TMPDIR/vis-docs-png"
```

This writes `ask.png`, `live-running.png`, `live-stop.png`,
`nesting-finding.png`, and `nesting-clear.png`. Copy approved PNGs to
`../../resources/vis-docs/assets/screenshots/`. Ask and the live panes
paint at 80 columns by 36 rows. The live clock is 12,000 ms. Ask uses only
an example password and checks that the renderer masks it. The two nesting
panes paint at 80 columns by 20 rows with the same before and after
Activity data as the accepted reference. No gateway or private session is
necessary.

## Capture Activity for review

```sh
for theme in blockether-dark blockether-light; do
  cargo run --locked -p vis-tui --example capture -- shell \
    --theme "$theme" --out "$TMPDIR/vis-shell-png-$theme"
done
```

The command writes `shell-activity.png` and `shell-activity-open.png`. It
uses `activity-shell.json`, the shared engine fixture. It shows the Bash
group first with its rows closed, then with the details open. To update the
fixture, use the engine's `shell-gallery-test/regenerate!`. Attach the Rust
PNGs and the Companion `Session/Activity` Storybook image for each theme
that you change. See the [removal list](REMOVAL.md) for the old HTML review.

## Capture the full terminal for the manual

Build the real client and the PTY runner. Use a fresh replay directory and
a fixed clock. This records cells from the Rust binary, not a live session.

```sh
cargo build --locked -p tuidiff -p vis-tui
mkdir -p "$TMPDIR/vis-docs-replay"
TUIDIFF_COLS=114 TUIDIFF_ROWS=30 \
TUIDIFF_WORKSPACE="$TMPDIR/vis-docs-replay/project" \
TUIDIFF_SCENARIO="$PWD/e2e/scenarios/docs-capture.tuid" \
  e2e/candidate.sh session dark "$TMPDIR/vis-docs-replay"
cargo run --locked -p vis-tui --example capture -- grid --theme blockether-dark --no-crop \
  --out "$TMPDIR/vis-docs-png" "$TMPDIR/vis-docs-replay/"tui-*.json
```

Use the PNGs for `tui-conversation.png`, `tui-sessions.png`, and
`tui-settings.png`. Keep the documentation links. Inspect the result
before you replace a checked-in image.

## Select and compare frames

Use `--frame first`, `--frame last`, `--frame N`, or `--frame all`.
The index starts at zero. The default is `all`. For `grid`, pass the
recorded frames in the order that you want. The command crops blank
margins and keeps one existing cell of padding. `--no-crop` keeps the full
grid. Each image has the case name or the input file name. Keep the PTY
JSON files separate from the PNGs.

To compare decoded pixels, point the command at two directories:

```sh
cargo run --locked -p vis-tui --example capture -- compare \
  "$TMPDIR/reference-png" "$TMPDIR/vis-docs-png" \
  ask.png live-running.png live-stop.png nesting-finding.png nesting-clear.png
```

The command reports the image sizes and the number of different RGBA
pixels in their overlap. See the [accepted reference](REFERENCE.md) for the
old export commands. A PNG checks the review raster, not terminal font
shaping. Use the grid tests to check symbols, colors, and style flags.

## Documentation image comparison

These Rust images and the tracked images at the accepted pin use the same
light theme, Noto Sans Mono, and 11 by 25 pixel cells. Each pair has the same
crop size. Glyph antialiasing and synthetic bold and italic differ because
Rust uses a different rasterizer. The live panes add the `LIVE` label and
show a different progress bar, table layout, and interrupt prompt. Nesting
shows the current Activity summary without a zero-mutation count.

The table compares the Rust output with both the tracked PNGs at the pin
and fresh PNGs from that commit's Clojure painter. The fresh Clojure PNGs
also use the `LIVE` label and current Activity summary.

| Image | Size | Changed pixels, tracked PNG | Changed pixels, fresh export |
| --- | --- | ---: | ---: |
| `ask.png` | 858 × 625 | 9,168 of 536,250 | 9,049 of 536,250 |
| `live-running.png` | 858 × 700 | 15,160 of 600,600 | 10,580 of 600,600 |
| `live-stop.png` | 858 × 700 | 19,761 of 600,600 | 13,955 of 600,600 |
| `nesting-finding.png` | 858 × 425 | 15,688 of 364,650 | 10,436 of 364,650 |
| `nesting-clear.png` | 858 × 425 | 14,728 of 364,650 | 9,796 of 364,650 |
