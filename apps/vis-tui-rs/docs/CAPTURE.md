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

## Check the five documentation panes against the reference

The accepted gallery already has the five inputs and grids for all ten
built-in themes. The capture test checks the actual documentation export
against these grids. It checks the symbols, colors, and style flags after
a JSON round trip. No changes to the production paint or goldens were
necessary.

For a fresh comparison, use the [pinned worktree](REFERENCE.md). Set
`ref` to its absolute path and start in `apps/vis-tui-rs`. The reference
script calls the original gallery exporter for these five cases only.

```sh
export TZ=UTC
capture_script="$PWD/bin/capture-reference.clj"
proof="$TMPDIR/vis-docs-proof"
theme=blockether-light
(
  cd "$ref/apps/vis-tui"
  eval "$(../../bin/require-graalvm --export)"
  clojure -Sdeps '{:aliases {:capture {:main-opts []}}}' -M:test:capture \
    "$capture_script" export "$proof/clj" "$theme"
)
for input in "$proof/clj/inputs/"*.json; do
  cmp "$input" "golden/gallery/inputs/$(basename "$input")" || exit 1
done
cargo run --locked -p vis-tui --example capture -- docs \
  --theme "$theme" --grid-json --out "$proof/rust/$theme"
cargo run --locked -p tuidiff -- compare "$proof/clj/$theme" "$proof/rust/$theme"
```

All five inputs matched byte for byte. All five grids matched cell for cell
in both Blockether light and Blockether dark.

### Compare pixels with one raster

The verifiers used the same `vis-tui-grid` review raster for both clients.
You can use it with the two sets of exported grids:

```sh
for grid in "$proof/clj/$theme/"*.json; do
  file=$(basename "$grid")
  cargo run --locked -p vis-tui --example capture -- review \
    "$grid" "$proof/rust/$theme/$file" "$proof/review/$file.png"
done
```

The left and middle panels show the reference and Rust grids. The right
panel marks different cells. The two panels matched in all five pairs in
each theme, with no different cells.

For the exact raster of the old manual images, use `cap/shot!` on the Rust
grids. This uses the old font shaping, antialiasing, and crop rules without
running the old UI painter. It is an optional check for these five panes,
not a dependency of the Rust capture command:

```sh
(
  cd "$ref/apps/vis-tui"
  eval "$(../../bin/require-graalvm --export)"
  clojure -Sdeps '{:aliases {:capture {:main-opts []}}}' -M:test:capture \
    "$capture_script" raster "$proof/rust-cap" "$proof/rust/$theme/"*.json
)
```

Compare this output and the standalone Rust output with a fresh light-theme
PNG export from the pinned Clojure painter (see [the export commands](REFERENCE.md)).
All images have the same size within each pair. The CAP raster gives **zero**
different decoded pixels in every frame. The standalone Rust raster still
has different glyph coverage and synthetic styles; those pixel differences
are not UI differences. The old checked-in PNGs at the pin predate some
of the painter changes and are not the parity reference.

| Image | Size | Changed pixels, shared CAP raster | Changed pixels, standalone Rust raster |
| --- | --- | ---: | ---: |
| `ask.png` | 858 × 625 | 0 of 536,250 | 9,049 of 536,250 |
| `live-running.png` | 858 × 700 | 0 of 600,600 | 10,580 of 600,600 |
| `live-stop.png` | 858 × 700 | 0 of 600,600 | 13,955 of 600,600 |
| `nesting-finding.png` | 858 × 425 | 0 of 364,650 | 10,436 of 364,650 |
| `nesting-clear.png` | 858 × 425 | 0 of 364,650 | 9,796 of 364,650 |
