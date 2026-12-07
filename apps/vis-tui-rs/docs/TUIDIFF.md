# End-to-end terminal checks

`tuidiff` is a development program. It runs a TUI in a pseudo terminal without
opening a window. The same script can drive the Clojure and Rust programs. It does not depend on either program.

From `apps/vis-tui-rs`:

```sh
cargo build -p tuidiff
target/debug/tuidiff run --cols 120 --rows 40 --theme dark \
  --script e2e/scenarios/session.tuid --out target/candidate -- your-tui-command
target/debug/tuidiff compare target/reference target/candidate
```

`run` sets `TERM=xterm-256color` and `COLORTERM=truecolor`. Add `--env KEY=VALUE`
once per variable to override the child environment. Use `--cwd DIR` to set the child
working directory (the system PTY backend otherwise selects it). `--theme light` gives
black text on a white default background in replies to OSC 10 and 11. The
default is white text on a black background. The emulator also answers device
attributes, cursor position, and window size queries.

Each `snap` writes a `vis-tui-grid/1` JSON file and a plain-text file. Only JSON
files take part in `compare`. The comparison ignores run boundaries and style
indices. It checks each visible cell and reports one-based row and column
positions. A missing snap or a cell difference exits nonzero. Use an empty
output directory for each run. A failed step writes `failure.txt` with the last
screen, not a golden for that step.

Add `--raw FILE` to save the PTY output bytes read by the scenario. The file
must not exist. Set `TUIDIFF_RAW_OUTPUT=1` with the replay scripts to write
`terminal.raw` in the output folder. Do not capture a private session.

A PTY snap also records the cursor row, column and visibility. `compare`
checks a visible cursor when both grids have one. Grids from the component
exporters have no cursor.

`tuidiff frames RAW` reads a raw capture. A frame is the bytes between
`ESC[?2026h` and `ESC[?2026l`. The JSON report gives the frame count and
sizes, frames that change nothing, screen clears, cell text and clears
outside a frame, and cursor hide and show counts. `--list` prints the bytes
and cell text of each frame. `--check steady` fails on a frame that changes
nothing, on text or a clear outside a frame, on an open frame, and on a
screen clear after the first frame. `--check resize` allows clears inside
frames. `tuidiff screens RAW --cols C --rows R` prints the visible text after
each frame that changes it. Use it to find a partial screen between two snaps.

The emulator is Alacritty Terminal. `vt100` 0.18 handles indexed and RGB colors,
wide characters and the alternate screen, but does not keep cell strikeout.
Alacritty keeps strikeout and the reverse flag. It does not expose a per-cell
blink flag; the reference TUI does not use SGR blink. This harness compares
terminal cells, not pixels, cursor shape, or graphics escape payloads. The
emulator measures the cells that arrive on the terminal; it does not calculate
layout on behalf of the application.

## Script steps

Use one step per line. Blank lines and lines that start with `#` are comments.
Use shell quoting for arguments, with no shell evaluation. A snapshot name
contains only ASCII letters, digits, hyphens, and underscores.

| Step | Effect |
| --- | --- |
| `wait-text "text" [timeout-ms]` | Wait for exact visible text. The default timeout is 60 seconds. |
| `wait-gone "text" [timeout-ms]` | Wait for text to disappear. First wait for it to appear if it can belong to a frame that has not painted yet. |
| `wait-at ROW COL "text" [timeout-ms]` | Wait for text to start at a one-based cell. A negative row counts from the bottom. |
| `wait-idle MS` | Wait until the PTY gives no output for `MS`, starting at this step. |
| `wait-exit CODE MS` | Wait up to `MS` for the child to exit with `CODE`. This must be the last step. An exit-only script can omit snapshots. |
| `keys C-x h` | Send a sequence of keys. Quote a token to type it literally. |
| `paste "text"` | Send text in bracketed-paste mode if the app enabled it. |
| `mouse click ROW COL` | Press and release the left button at one-based coordinates. |
| `mouse click-marker CHAR` | Wait for one visible copy of the character and click its cell. |
| `mouse press ROW COL` | Press the left button. Use `drag`, `release`, or `move` to send the other pointer events. |
| `send-hex 1b 5b` | Send bytes as given. Use separate steps to split a terminal report. |
| `mouse wheel-up ROW COL` | Send one upward wheel step. Use `wheel-down` or `wheel` for down. |
| `resize COLS ROWS` | Change the emulator size and the PTY window size. |
| `sleep MS` | Process terminal output and wait for `MS`. |
| `snap NAME [ROW COL "text" ...]` | Save `NAME.json` and `NAME.txt`. If the step has positions, capture when all positions match in the same frame. |

Named keys include `Enter`, `Esc`, `Tab`, `BackTab`, `Backspace`, `Insert`,
`Delete`, the four arrows, `PageUp`, `PageDown`, `Home`, `End`, and `F1` through
`F12`. `C-x` sends a control key. `M-x` sends an Escape prefix. Use `M-S-Up` or `M-S-Down` for Shift+Meta arrows. For example,
`keys "Enter" Enter` types the word `Enter` and then presses Enter.

## Gateway worlds

Run a local test gateway with an empty `VIS_HOME`. Do not record user sessions
or provider settings. Request and response bodies can contain private data.
The record command forwards its upstream token, but does not save it as a
header in the world. The replay server binds to loopback and has no
credentials or upstream connection.

```sh
target/debug/tuidiff gateway record --upstream http://127.0.0.1:17383 \
  --token "$TEST_GATEWAY_TOKEN" --out world.json --port 17387
target/debug/tuidiff gateway replay world.json --port 17387
```

Point the TUI at `http://127.0.0.1:17387` with `--gateway` and pass the test token
with `--gateway-token`. During replay, any dummy token works. Start a new
replay server for each run. Stop the record server after the client exits and
before starting replay on the same port.

The recorder writes the world after each complete HTTP response and during
open SSE streams. During replay, a response matches the method, path, sorted
query names, JSON body (when it is JSON), and cache or SSE resume headers.
Repeated query values keep their order. A replay uses multiple responses for
one request in record order. Only GET and HEAD can reuse a final response.
The replay does not compare the retry key that session creation generates for
each process. It still compares the rest of that request body. An unrecorded
request returns an error. SSE keeps the recorded bytes and order.
Pass `--timing` to replay the recorded delays as well. A stream that did not
close during recording stays open on replay. Pass `--workspace DIR` to use
`DIR` in place of the project root that the world recorded (the `root` of
its project or session creation request). The client sends its canonical
working directory, so the recorded root can differ on another host. The
replay scripts pass the canonical `TUIDIFF_WORKSPACE`.

## Reference runs

Start with `cargo build --locked -p tuidiff -p vis-tui` in `apps/vis-tui-rs`.
Replay the checked-in scenarios on Rust:

```sh
export TUIDIFF_WORKSPACE="$TMPDIR/tuidiff-workspace"
for theme in dark light; do
  ./e2e/candidate.sh empty "$theme" "target/candidate-empty-$theme"
  ./e2e/candidate.sh session "$theme" "target/candidate-session-$theme"
done
```

The Clojure exporter, reference gateway recorder, and old client are in the
[pinned worktree](REFERENCE.md). Set `VIS_TUI_REFERENCE_ROOT` to that worktree
for current replay scripts that compare both clients. Use `tuidiff compare`
on the reference and candidate output directories. The PTY fixture set has
12 original screens. Both clients use the gateway replay, not the live engine.

The empty world has no saved sessions or providers. The app opens provider
settings before it can create a session. The session world starts in the saved
Scratch pad session. The script opens the navigator, then a completed turn
with Markdown, a code fence and Activity. It also opens keyboard help and
settings. The Activity data comes from the engine's `activity-shell.json`
fixture. The scripts do not start a turn.

To record a new world for comparison with the old client, follow the recording
steps in `docs/TUIDIFF.md` in the pinned worktree. Replay an existing world
before you record new data. The checked-in worlds use
`/private/tmp/tuidiff-slice/project` as their canonical workspace. Set
`TUIDIFF_WORKSPACE` to a writable scratch directory for the candidate run.


The `palette-saved-fork` world uses the `sessions` fixture and
`keys-palette-saved-fork.tuid`. It records the fork mutation and the new
session reads. Replace the fixture database path in `/healthz` and the
`status` of `/v1/clients` with `/tmp/tuidiff-fixture/state.sqlite` before
check-in. The clients do not use that path. `TUIDIFF_WORLD` selects a record
without replacing `session.json`.

The `extensions` world uses the `keybindings` fixture and
`keys-extensions.tuid`. It records the binding catalog and the run result.
If the release reply from `/v1/clients/:id` reports a database path, replace
it in the same way. To compare the open notice gap, run
`bash e2e/check-keys.sh extensions`. The comparison fails until the notice
matches the reference.

Use a new client state folder, the recorded gateway and `TZ=UTC` for every
run. Session IDs, timestamps and elapsed times in the finished transcript come
from the world. Wait for a marker that the old frame cannot satisfy. After a
resize, check a cell at its new position: the emulator can still show text
from the old frame. A quiet PTY does not show that the client handled a resize.

## Size matrix

`e2e/check-sizes.sh OUT [CASE ...]` runs the `session`, `resize`, `empty`,
`ask`, `activity`, `model`, `slash` and `form` cases at 80x24, 100x30, 120x40,
160x50 and 220x60 in both themes. Each run saves `terminal.raw`. With
`VIS_TUI_REFERENCE_ROOT` set, the script runs the old client too and
compares the cells and the cursor. It checks the Rust frames with
`tuidiff frames --check`. Set `SIZES`, `THEMES` or `CLIENTS=candidate` to
select runs. `GOLDEN=golden/e2e/sizes` compares the Rust client with the
grids that the old client wrote. `RECORD=DIR` copies the old client grids to
`DIR`. The scenarios use text marks, not fixed rows, so one script works at
each size. The `resize` case starts at the given size and then changes the
size five times.

The `pty_sizes` test in `crates/vis-tui` runs a part of this matrix against
`golden/e2e/sizes`. Set `VIS_TUI_SIZES_FULL=1` to run all of it. Never write
these grids by hand: record them from the old client.

## Set time in a scenario

Add `clock EPOCH_MS` as the first step to give both clients a fixed time.
Use `tick DELTA_MS` to advance that time and wait for the client to paint.
For example:

```text
clock 1796527200000
wait-text "Vis is thinking"
snap thinking
tick 400
snap thinking-later
```

Use the gateway world's epoch when the screen shows elapsed time from a
recorded gateway timestamp. A `sleep` or `wait-text` step does not advance this
clock. Gateway replay delays, PTY deadlines, and network I/O still use real time. Do not use `tick` while a blocking reference dialog owns the screen.

The harness sets `VIS_TUI_CLOCK` to a private directory. It publishes the
current epoch milliseconds in `now-ms`; the client writes `painted-ms` after
the frame goes to the terminal. The variable is not needed in a normal run.

## Team and live view runs

The team fixture has 42 saved sessions, four children, one open child
question, and two background tasks. The parent receives the question; the
team dock keeps that child in the running state. The live fixture opens a
canvas panel and sends two patches on the subscribed session stream. The
scenarios capture both screen sizes. The navigator opens its dialogs at
each initial size.

Prepare the clients as above. From `apps/vis-tui-rs`, run:

```sh
CARGO_BUILD_JOBS=4 nice -n 10 cargo build -p tuidiff -p vis-tui
for theme in dark light; do
  for scene in team-dock live-canvas live-motion; do
    for client in reference candidate; do
      ./e2e/"$client".sh "$scene" "$theme" "target/$client-$scene-$theme"
    done
    target/debug/tuidiff compare "target/reference-$scene-$theme" "target/candidate-$scene-$theme"
    target/debug/tuidiff compare "golden/e2e/$scene/$theme" "target/candidate-$scene-$theme"
  done
  for size in 120x40 80x24; do
    for client in reference candidate; do
      TUIDIFF_COLS=${size%x*} TUIDIFF_ROWS=${size#*x} ./e2e/"$client".sh \
        team-navigation "$theme" "target/$client-team-navigation-$theme-$size"
    done
    target/debug/tuidiff compare "target/reference-team-navigation-$theme-$size" \
      "target/candidate-team-navigation-$theme-$size"
    target/debug/tuidiff compare "golden/e2e/team-navigation/$theme/$size" \
      "target/candidate-team-navigation-$theme-$size"
  done
done
```

To make a new recording, use the gateway setup above with
`com.blockether.vis.tui.golden.tuidiff-team` instead of
`com.blockether.vis.tui.golden.tuidiff`. Pass `team-dock`, `team-navigation`,
`live-canvas`, or `live-motion` after the port. Start a new gateway for each live recording
so its canvas opens at the start of the session feed. Record the reference
run, then add any additional request keys from a candidate recording of the
same test gateway. Keep the existing responses for duplicate keys. Put `after_step` on the first
SSE chunk of a patch that must wait for an earlier capture. Run `release N`
after that capture. The live replay does not use the recorded SSE delays.

The motion run captures a running agent at 0 and 2 seconds. It captures
an active spinner and a canvas card and edge at two phases of the same
clock. A gateway patch then advances the progress bar from 25% to 75%.
Run the candidate with the normal clock to check that a quiet panel still
changes its spinner frame without a key or gateway patch:

```sh
TUIDIFF_SCENARIO=e2e/scenarios/live-motion-wall.tuid \
  ./e2e/candidate.sh live-motion dark target/candidate-live-motion-wall
```

To regenerate old team, navigation, and live view goldens, use the
[pinned exporter](REFERENCE.md). The navigator records a page-up, a
filter, and the transcript search.

## Turn runs

The turn scenes capture a streamed response, a queued prompt, and cancellation
with `Esc` or `Ctrl-C`. Replay holds each SSE phase until the recorded request
arrives. For a chunk with `after_step`, the script must also run `release N`.
A GET fixture can set `from_step` to return the recorded result after the
script releases that step. This makes the saved turn read depend on the replay
phase, not on how many times the client read a running turn.
The fixed clock lets each client paint a known elapsed time.

From `apps/vis-tui-rs`, run:

```sh
cargo build --locked -p tuidiff -p vis-tui
./e2e/turn.sh candidate turn-stream dark target/candidate-turn-stream
```

For the 32-frame comparison across both clients, use the turn proof in the
pinned worktree. Its exporter writes the reference frames to `OUT/e2e/turn`.

## Queue read failure at reconnect

The probe uses the recorded `reconnect.json` stream. It adds queued rows,
a refused move, a failed queue GET, and a new queue snapshot. The first
stream closes after the failed GET. The second stream has the same epoch.

Run this probe on a checkout with the queue key routes (`ae933e4ed`):

```sh
CARGO_BUILD_JOBS=4 nice -n 10 cargo build -p tuidiff -p vis-tui
python3 e2e/queue-reconnect.py target/queue-reconnect-proof
```

The probe records the requests from both clients. Rust must omit `after` and
`epoch` from the second attach control. It then reads the canonical queue and
shows its new row. The reference sends `after: 1` and does not read the queue
again. **DIFFERENT by intent: client.clj:2397**. The probe checks wire requests
and screen text, not equality between the two screens.

## Attach control recovery

Use the Clojure reference at `ebfbd7ac1`. The probe starts from the recorded
`reconnect.json` stream. It injects a 413 or 500 reply on the first control
after the stream closes. Each client must retry on the same stream with a
larger attach ID and the same applied cursor. The probe checks the requests
and compares the recovered screen in both themes.

```sh
CARGO_BUILD_JOBS=4 nice -n 10 cargo build -p tuidiff -p vis-tui
python3 e2e/attach-recovery.py "$(mktemp -d)"
CARGO_BUILD_JOBS=4 nice -n 10 cargo test -p vis-tui-wire events::attach
```

The Rust tests use synthetic time for the recovery matrix. They also check
batch isolation, the generation boundary, late snapshots after a transport
timeout, and detach retry for a watch that leaves the recent list.
