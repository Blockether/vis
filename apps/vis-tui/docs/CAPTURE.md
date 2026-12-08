# Capture the terminal client

Run `capture` from the source checkout in `apps/vis-tui`. Use a fresh output
directory for review. The example replaces any PNG with the same name.

## Capture documentation panes

```sh
CARGO_INCREMENTAL=0 cargo run --locked -j2 -p vis-tui --example capture -- docs \
  --theme blockether-light --out "$TMPDIR/vis-docs-png"
```

Use fixtures for each capture. Copy approved PNGs to
`../../resources/vis-docs/assets/screenshots/`.

| PNGs | Size (columns × rows) | Fixture details |
|---|---|---|
| `ask.png` | 80 × 36 | Checks that the example password is masked |
| `live-running.png`, `live-stop.png` | 80 × 36 | Clock at 12,000 ms |
| `nesting-finding.png`, `nesting-clear.png` | 80 × 20 | Activity fixtures |

## Capture Activity for review

```sh
for theme in blockether-dark blockether-light; do
  CARGO_INCREMENTAL=0 cargo run --locked -j2 -p vis-tui --example capture -- shell \
    --theme "$theme" --out "$TMPDIR/vis-shell-png-$theme"
done
```

| PNG | Bash group from the shared `contract/fixtures/activity-shell.json` |
|---|---|
| `shell-activity.png` | Rows closed |
| `shell-activity-open.png` | Details open |

For each changed theme, attach both PNGs and a Companion picture of the same
Activity (`npm run dev`).

## Capture the full terminal for the manual

Replay with a fixed clock in a fresh directory to capture the Rust client's cells.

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

Review the PNGs before replacing `tui-conversation.png`, `tui-sessions.png`,
or `tui-settings.png`. Keep the documentation links.

## Select and compare frames

| Option | Effect |
|---|---|
| `--frame first`, `--frame last`, `--frame N`, `--frame all` | Select frames. `N` starts at zero. Default is `all`. |
| `--no-crop` | Keep the full grid. By default, crop blank margins and keep one existing cell of padding. |

Pass `grid` frames in order. PNGs use case or input file names. Store PTY JSON
and PNGs in separate directories.

```sh
CARGO_INCREMENTAL=0 cargo run --locked -j2 -p vis-tui --example capture -- compare \
  "$TMPDIR/approved-png" "$TMPDIR/vis-docs-png" \
  ask.png live-running.png live-stop.png nesting-finding.png nesting-clear.png
```

Compare two directories to get image sizes and the count of differing decoded
RGBA pixels in the overlap. Review pixels in the PNG and check labels and
layout with [render tests](GRID.md).
