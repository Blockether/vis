# End-to-end terminal checks

`tuidiff` is a development program. It runs a TUI in a pseudo terminal without
opening a window. It drives the terminal client from a script.

From the repository root:

```sh
cargo build -p tuidiff -p vis-tui
target/debug/tuidiff run --cols 120 --rows 40 --theme dark \
  --script apps/vis-tui/e2e/scenarios/session.tuid --out target/candidate -- target/debug/vis-tui
target/debug/tuidiff compare apps/vis-tui/golden/e2e/dark target/candidate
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
blink flag; the TUI does not use SGR blink. This harness compares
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
The record command forwards its origin token, but does not save it as a
header in the world. The replay server binds to loopback and has no
credentials or origin connection.

```sh
target/debug/tuidiff gateway record --origin http://127.0.0.1:17383 \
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

## Replay runs

From the repository root, replay the checked-in scenarios:

```sh
cargo build --locked -p tuidiff -p vis-tui
for theme in dark light; do
  apps/vis-tui/e2e/candidate.sh empty "$theme" "target/candidate-empty-$theme"
  apps/vis-tui/e2e/candidate.sh session "$theme" "target/candidate-session-$theme"
done
```

Run any other scenario with `TUIDIFF_SCENARIO=$PWD/apps/vis-tui/e2e/scenarios/NAME.tuid`.
Use `tuidiff compare` on a golden directory and the candidate output directory.
The scenarios use the gateway replay, not a live engine. Each screen comes from
the production TUI running in the PTY, not a component mock. The TUI resolves its
theme before it writes cell colors.

The empty world has no saved sessions or providers. The app opens provider
settings before it can create a session. The session world starts in the saved
Scratch pad session. The script opens the navigator, then a completed turn
with Markdown, a code fence and Activity. It also opens keyboard help and
settings. The Activity data comes from the `contract/fixtures/activity-shell.json`
fixture. The scripts do not start a turn.

To record a new world, start a test gateway on a loopback port with an empty
`VIS_HOME` and the workspace `/tmp/tuidiff-slice/project`. In a separate shell,
start `gateway record` with the token from this test gateway's `gateway.token`
file. Run `apps/vis-tui/e2e/candidate.sh session dark target/record http://127.0.0.1:17387`
(or `empty` for the empty world) while recording. Take a new recording for a
new protocol or canonical workspace path. The checked-in worlds use
`/private/tmp/tuidiff-slice/project`, the macOS canonical path for the
default workspace. `TUIDIFF_WORKSPACE` can select a different path for
a new recording and its replay.

Use a new client state folder, the recorded world and `TZ=UTC` for every
run. Session IDs, timestamps and elapsed times in the finished transcript come
from the world. The scripts wait for visible markers before capture and let
redraws finish.

## Set time in a scenario

Add `clock EPOCH_MS` as the first step to give the client a fixed time.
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
gateway timestamp in the world. A `sleep` or `wait-text` step does not advance this
clock. Gateway replay delays, PTY deadlines, and network I/O still use real time.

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

From the repository root, run:

```sh
CARGO_BUILD_JOBS=2 nice -n 10 cargo build -p tuidiff -p vis-tui
for theme in dark light; do
  for scene in team-dock live-canvas live-motion; do
    apps/vis-tui/e2e/candidate.sh "$scene" "$theme" "target/candidate-$scene-$theme"
    target/debug/tuidiff compare "apps/vis-tui/golden/e2e/$scene/$theme" "target/candidate-$scene-$theme"
  done
  for size in 120x40 80x24; do
    TUIDIFF_COLS=${size%x*} TUIDIFF_ROWS=${size#*x} apps/vis-tui/e2e/candidate.sh \
      team-navigation "$theme" "target/candidate-team-navigation-$theme-$size"
    target/debug/tuidiff compare "apps/vis-tui/golden/e2e/team-navigation/$theme/$size" \
      "target/candidate-team-navigation-$theme-$size"
  done
done
```

To make a new recording, use the gateway setup above. Start a new gateway for
each live recording so its canvas opens at the start of the session feed. Keep
the recorded SSE delays.

The motion run captures a running agent at 0 and 2 seconds. It captures
an active spinner and a canvas card and edge at two phases of the same
clock. A gateway patch then advances the progress bar from 25% to 75%.
Run the client with the normal clock to check that a quiet panel still
changes its spinner frame without a key or gateway patch:

```sh
TUIDIFF_SCENARIO=$PWD/apps/vis-tui/e2e/scenarios/live-motion-wall.tuid \
  apps/vis-tui/e2e/candidate.sh live-motion dark target/candidate-live-motion-wall
```

The navigator records a page-up, a filter, and the transcript search.

## Turn runs

The turn scenes capture a streamed response, a queued prompt, and cancellation
with `Esc` or `Ctrl-C`. Replay holds each SSE phase until the recorded request
arrives. For a chunk with `after_step`, the script must also run `release N`.
The fixed clock lets the client paint a known elapsed time.

From the repository root, run:

```sh
CARGO_BUILD_JOBS=2 nice -n 10 cargo build -p tuidiff -p vis-tui
apps/vis-tui/e2e/turn.sh turn-stream dark target/candidate-turn-stream
```

See `TUIDIFF-TURN.md` for the full turn matrix.
