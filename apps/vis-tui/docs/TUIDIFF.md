# End-to-end terminal checks

`tuidiff` is a test tool that runs TUI scripts in a pseudo terminal (PTY)
without opening a window.

From the repository root:

```sh
CARGO_INCREMENTAL=0 cargo build --locked -j2 -p tuidiff -p vis-tui
apps/vis-tui/e2e/candidate.sh session dark "$(mktemp -d "$TMPDIR/vis-session.XXXXXX")"
```

Alacritty turns the client's bytes into text, colors, and cell styles. It answers
device attribute, cursor position, and window size queries. Use a fresh output
directory and a test session for each run. A failed step saves the last screen
to `failure.txt`.

| `run` option | Effect |
|---|---|
| `--env KEY=VALUE` | Override the child environment, once per variable. Defaults include `TERM=xterm-256color` and `COLORTERM=truecolor`. |
| `--cwd DIR` | Set the child's working directory. Otherwise the system PTY backend picks it. |
| `--theme light` | Reply to OSC 10 and 11 with black text on white. The default is white on black. |
| `--raw FILE` | Save the PTY bytes read by the scenario. Pick a file that doesn't exist. Set `TUIDIFF_RAW_OUTPUT=1` for replay scripts to write `terminal.raw` in the output directory. |

A synchronized frame starts with `ESC[?2026h` and ends with `ESC[?2026l`.

| Command or flag | Result |
|---|---|
| `tuidiff frames RAW` | JSON with the frame count and sizes. It also counts unchanged frames, screen clears, text and clears outside frames, and cursor hides and shows. |
| `--list` | Show each frame's byte count and cell text. |
| `--check steady` | Fail on missing, open, or unchanged frames, text or clears outside a frame, or a screen clear after the first frame. |
| `--check resize` | Run the same checks but allow clears inside frames. |
| `tuidiff screens RAW --cols C --rows R` | Print visible text after each frame that changes it. Find partial screens between snapshots. |

## Script steps

Use one step per line. The runner skips blanks and lines starting with `#`.
It reads shell quotes without evaluating the arguments. Snapshot names use
ASCII letters, digits, hyphens, and underscores.

| Step | Effect |
| --- | --- |
| `wait-text "text" [timeout-ms]` | Wait for a literal substring of visible text. Default timeout is 60 seconds. |
| `wait-gone "text" [timeout-ms]` | Wait for text to disappear. Use `wait-text` first if it might still appear. |
| `wait-at ROW COL "text" [timeout-ms]` | Wait for text to start at a one-based cell. Negative rows count from the bottom. |
| `wait-idle MS` | Wait for `MS` of PTY silence, starting at this step. |
| `wait-exit CODE MS` | As the last step, wait up to `MS` for exit status `CODE`. Exit-only scripts may skip snapshots. |
| `keys C-x h` | Send a sequence of keys. Quote a token to type it literally. |
| `paste "text"` | Send text in bracketed-paste mode if the app enabled it. |
| `mouse click ROW COL` | Press and release the left button at one-based coordinates. |
| `mouse click-marker CHAR` | Wait for one visible copy of the character and click its cell. |
| `mouse press ROW COL` | Press the left button. Use `drag`, `release`, or `move` to send the other pointer events. |
| `send-hex 1b 5b` | Send bytes as given. Use separate steps to split a terminal report. |
| `mouse wheel-up ROW COL` | Send one upward wheel step. Use `wheel-down` or `wheel` for down. |
| `resize COLS ROWS` | Change the emulator size and the PTY window size. |
| `sleep MS` | Process terminal output and wait for `MS`. |
| `snap NAME [ROW COL "text" ...]` | Save [grid JSON](GRID.md#capture-format) to `NAME.json` and plain text to `NAME.txt`. Wait for all given positions to match in one frame. |

`keys "Enter" Enter` types `Enter`, then presses Enter.

| Keys | Names or effect |
|---|---|
| Named keys | `Enter`, `Esc`, `Tab`, `BackTab`, `Backspace`, `Insert`, `Delete`, four arrows, `PageUp`, `PageDown`, `Home`, `End`, `F1`–`F12` |
| `C-x`, `M-x` | Control key and Escape prefix, respectively |
| `M-S-Up`, `M-S-Down` | Shift+Meta arrows |

## Gateway worlds

Record only test sessions and test provider settings. Request and response
bodies can contain private data. Start a local test gateway with an empty `VIS_HOME`.

```sh
target/debug/tuidiff gateway record --origin http://127.0.0.1:17383 \
  --token "$TEST_GATEWAY_TOKEN" --out world.json --port 17387
target/debug/tuidiff gateway replay world.json --port 17387
```

Start the recorder first. Point the TUI at `--gateway http://127.0.0.1:17387`
and pass the test token with `--gateway-token`. After the client exits, stop
the recorder before reusing its port. Start a fresh replay server per run.
Any dummy client token works in replay.

| Behavior | Rule |
|---|---|
| Recording | Forwards the origin token without saving its header. Writes the world after each complete HTTP response and during open SSE streams. |
| Replay server | Binds to loopback, with no credentials or connection to the origin. |
| Request match | Compares method, path, sorted query names (keeping repeated values in order), JSON body, and cache or SSE resume headers. Skips only the per-process retry key in the session creation body. An unrecorded request returns an error. |
| Response order | Serves responses for the same request in record order. Only GET and HEAD can reuse the final response. |
| SSE | Keeps the recorded bytes and order. Streams left open in the recording stay open. Use `--timing` to keep recorded delays. |
| `--root DIR` | Replaces the recorded `root` from project or session creation. The client sends its canonical working directory, which can differ by host. The replay scripts pass the canonical `TUIDIFF_ROOT`. |

## Replay runs

From the repository root:

```sh
CARGO_INCREMENTAL=0 cargo build --locked -j2 -p tuidiff -p vis-tui
for theme in dark light; do
  apps/vis-tui/e2e/candidate.sh empty "$theme" "target/candidate-empty-$theme"
  apps/vis-tui/e2e/candidate.sh session "$theme" "target/candidate-session-$theme"
done
```

Scripts send input to the production TUI. They wait for visible text from
the replay world and let redraws finish before capture. Use
`e2e/check-sizes.sh` to check frame updates across sizes and
`e2e/check-queue.sh` for queue actions.

Run `apps/vis-tui/e2e/frame-suite.sh dark OUT` from the repository root after
building both binaries and installing Node.js. It checks transcript text in each
synchronized frame and keeps the reading row fixed while streaming or resizing.
It also checks the raw stream for empty frames and unsynchronized text or clears.

Compare two builds with the same fixture and test clock:

```sh
TUIDIFF_COLS=80 apps/vis-tui/e2e/frame-suite.sh compare dark target/parity \
  /absolute/path/to/main/vis-tui /absolute/path/to/candidate/vis-tui
```

Use a new output directory. Set `TUIDIFF_COLS=200` for a wide terminal or
`TUIDIFF_FRAME_IDLE_MS=500` for slower input pacing. The comparison reports
all differing checkpoints and shows the first grid diff. It compares text,
styles, and cursor at settled snapshots, not the number or timing of animation
frames. Both runs still check the raw stream and the reading row.

| Scenario | What it opens |
|---|---|
| `empty` | Provider settings before session creation. The world has no saved sessions or providers. |
| `session` | Saved Scratch pad session, navigator, then a completed turn with Markdown, a code fence, and Activity from `contract/fixtures/activity-shell.json`. Also opens keyboard help and settings. |
| Other | Set `TUIDIFF_SCENARIO=$PWD/apps/vis-tui/e2e/scenarios/NAME.tuid`. |

Both scenarios replay existing data without starting a turn. Each replay
uses fresh client state and `TZ=UTC`. The world supplies session IDs,
timestamps, and elapsed times in the finished transcript.

Record again when the protocol or canonical session root path changes.

1. Start a loopback test gateway with an empty `VIS_HOME` and session root
   `/tmp/tuidiff-slice/project`. Checked-in worlds use the canonical macOS path
   `/private/tmp/tuidiff-slice/project`.
2. In another shell, start `gateway record` with the token from the test
   gateway's `gateway.token`.
3. While recording, run `apps/vis-tui/e2e/candidate.sh session dark target/record http://127.0.0.1:17387`.
   Use `empty` in place of `session` for the empty world.

Set `TUIDIFF_WORKSPACE` to choose another path for recording and replay.

## Set time in a scenario

Start with `clock EPOCH_MS` to fix the clock. Use `tick DELTA_MS` to advance it
and wait for paint.

```text
clock 1796527200000
wait-text "Vis is thinking"
snap thinking
tick 400
snap thinking-later
```

Use the world's epoch for elapsed time based on gateway timestamps.
`sleep`, `wait-text`, replay delays, PTY deadlines, and network I/O use real time.

For fixed-clock scripts, the harness points `VIS_TUI_CLOCK` at a private
directory and writes epoch milliseconds to `now-ms`. The client writes
`painted-ms` after sending the frame to the terminal.

## Team and live view runs

From the repository root:

```sh
CARGO_INCREMENTAL=0 cargo build --locked -j2 -p tuidiff -p vis-tui
for theme in dark light; do
  for scene in team-dock live-motion; do
    apps/vis-tui/e2e/candidate.sh "$scene" "$theme" "target/candidate-$scene-$theme"
  done
  for size in 120x40 80x24; do
    TUIDIFF_COLS=${size%x*} TUIDIFF_ROWS=${size#*x} apps/vis-tui/e2e/candidate.sh \
      team-navigation "$theme" "target/candidate-team-navigation-$theme-$size"
  done
done
```

| Scenario | What it captures |
|---|---|
| `team-dock` | 42 saved sessions, four children, one open child question, and two background tasks. The parent gets the question and the dock keeps that child running. |
| `team-navigation` | Dialogs at each initial size, page-up, filter, and transcript search. |
| `live-motion` | A running agent at 0 and 2 seconds. A spinner at two phases of the same clock. A gateway patch moves progress from 25% to 75%. |

The scenarios capture both sizes. For each live recording, use a fresh
[test gateway](#gateway-worlds) so the live view opens at the start of the
session feed. Keep the recorded SSE delays.

Use the normal clock to check that the quiet panel's spinner moves without
keys or gateway patches.

```sh
TUIDIFF_SCENARIO=$PWD/apps/vis-tui/e2e/scenarios/live-motion-wall.tuid \
  apps/vis-tui/e2e/candidate.sh live-motion dark target/candidate-live-motion-wall
```

## Turn runs

Capture streaming, queueing, and cancellation with `Esc` or `Ctrl-C`. Replay
waits for the recorded request at each SSE phase and for `release N` on chunks
with `after_step`. Fix the clock for a known elapsed time.

From the repository root:

```sh
CARGO_INCREMENTAL=0 cargo build --locked -j2 -p tuidiff -p vis-tui
apps/vis-tui/e2e/turn.sh turn-stream dark target/candidate-turn-stream
```

[Full turn matrix](TUIDIFF-TURN.md)
