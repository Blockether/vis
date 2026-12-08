# Capture the terminal client

Run these commands from `apps/vis-tui`. The `capture` example is a
development tool. The installed TUI does not include it. Use a new output
directory for review. The command replaces PNGs with the same names.

## Capture documentation panes

```sh
CARGO_INCREMENTAL=0 cargo run --locked -j2 -p vis-tui --example capture -- docs \
  --theme blockether-light --out "$TMPDIR/vis-docs-png"
```

This writes `ask.png`, `live-running.png`, `live-stop.png`,
`nesting-finding.png`, and `nesting-clear.png`. Copy approved PNGs to
`../../resources/vis-docs/assets/screenshots/`. Ask and the live panes
paint at 80 columns by 36 rows. The live clock is 12,000 ms. Ask uses only
an example password and checks that the renderer masks it. The two nesting
panes paint at 80 columns by 20 rows from the Activity fixtures.
Use the fixture data for each capture.

## Capture Activity for review

```sh
for theme in blockether-dark blockether-light; do
  CARGO_INCREMENTAL=0 cargo run --locked -j2 -p vis-tui --example capture -- shell \
    --theme "$theme" --out "$TMPDIR/vis-shell-png-$theme"
done
```

The command writes `shell-activity.png` and `shell-activity-open.png`. It
uses `activity-shell.json`, the shared engine fixture. It shows the Bash
group first with its rows closed, then with the details open. Attach the
terminal PNGs and the Companion `Session/Activity` Storybook image for each
theme that you change.

## Capture the full terminal for the manual

Build the real client and the PTY runner. Use a fresh replay directory and
a fixed clock. This records cells from the Rust binary, not a live session.

```sh
CARGO_INCREMENTAL=0 cargo build --locked -j2 -p tuidiff -p vis-tui
mkdir -p "$TMPDIR/vis-docs-replay"
TUIDIFF_COLS=114 TUIDIFF_ROWS=30 \
TUIDIFF_WORKSPACE="$TMPDIR/vis-docs-replay/project" \
TUIDIFF_SCENARIO="$PWD/e2e/scenarios/docs-capture.tuid" \
  e2e/candidate.sh session dark "$TMPDIR/vis-docs-replay"
CARGO_INCREMENTAL=0 cargo run --locked -j2 -p vis-tui --example capture -- grid --theme blockether-dark --no-crop \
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
CARGO_INCREMENTAL=0 cargo run --locked -j2 -p vis-tui --example capture -- compare \
  "$TMPDIR/approved-png" "$TMPDIR/vis-docs-png" \
  ask.png live-running.png live-stop.png nesting-finding.png nesting-clear.png
```

The command reports the image sizes and the number of different RGBA
pixels in their overlap. Use the PNG to review the raster. Use the render tests to check visible
labels and layout.
