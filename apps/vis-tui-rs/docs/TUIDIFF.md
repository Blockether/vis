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
| `wait-gone "text" [timeout-ms]` | Wait until the text is no longer visible. The default timeout is 60 seconds. |
| `wait-idle MS` | Wait until the PTY gives no output for `MS`, starting at this step. |
| `keys C-x h` | Send a sequence of keys. Quote a token to type it literally. |
| `paste "text"` | Send text in bracketed-paste mode if the app enabled it. |
| `mouse click ROW COL` | Press and release the left button at one-based coordinates. |
| `mouse wheel-up ROW COL` | Send one upward wheel step. Use `wheel-down` or `wheel` for down. |
| `resize COLS ROWS` | Change the emulator size and the PTY window size. |
| `sleep MS` | Process terminal output and wait for `MS`. |
| `snap NAME` | Save `NAME.json` and `NAME.txt`. |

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
close during recording stays open on replay.

## Reference runs

From the repository root, prepare the dependencies for the clients and gateway:

```sh
clojure -X:deps prep
clojure -T:build jail-prebuild
(cd apps/vis-tui && clojure -X:deps prep)
(cd apps/vis-tui-rs && cargo build -p tuidiff)
```

From `apps/vis-tui-rs`, run both scenarios twice and compare the screens:

```sh
for theme in dark light; do
  for run in 1 2; do
    ./e2e/reference.sh empty "$theme" "target/reference-$theme-$run"
    ./e2e/reference.sh session "$theme" "target/reference-$theme-$run"
  done
  target/debug/tuidiff compare "target/reference-$theme-1" "target/reference-$theme-2"
done
```

To export the checked-in JSON and text files, run this from the repository root:

```sh
clojure -J-XX:TieredStopAtLevel=1 -J--enable-preview -J--enable-native-access=ALL-UNNAMED \
  -Sdeps '{:paths ["src" "resources" "target/vis-jail" "test" "apps/vis-tui/test"]}' \
  -M -e "(require 'com.blockether.vis.tui.golden.tuidiff) \
          (println (com.blockether.vis.tui.golden.tuidiff/export! \
                     \"apps/vis-tui-rs/golden/e2e\")) \
          (shutdown-agents)"
```

The exporter counts 12 screens. Each screen comes from the production TUI
running in the PTY, not a component mock. The TUI resolves its theme before
it writes cell colors. The snapshots do not use theme roles.

The empty world has no saved sessions or providers. The app opens provider
settings before it can create a session. The session world starts in the saved
Scratch pad session. The script opens the navigator, then a completed turn
with Markdown, a code fence and Activity. It also opens keyboard help and
settings. The Activity data comes from the engine's `activity-shell.json`
fixture. The scripts do not start a turn.

To record a new world, first start a real gateway from the repository root
with an empty test state directory:

```sh
export VIS_HOME=$(mktemp -d)
mkdir -p /tmp/tuidiff-slice/project
clojure -J-XX:TieredStopAtLevel=1 -J--enable-preview -J--enable-native-access=ALL-UNNAMED \
  -Sdeps '{:paths ["src" "resources" "target/vis-jail" "test" "apps/vis-tui/test"]}' \
  -M -m com.blockether.vis.tui.golden.tuidiff 17383 sessions /tmp/tuidiff-slice/project
```

Use `empty` instead of `sessions` to start with an empty database. The empty
world uses the test runtime adapter and has no providers. In a separate shell,
start `gateway record` with the token from this test gateway's `gateway.token`
file. Run `./e2e/reference.sh session dark target/record http://127.0.0.1:17387`
(or `empty` for the empty world) while recording. Take a new recording for a
new protocol or canonical workspace path. The checked-in worlds use
`/private/tmp/tuidiff-slice/project`, the macOS canonical path for the
default workspace. `TUIDIFF_WORKSPACE` can select a different path for
a new recording and its replay.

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
from the world. The scripts wait for visible markers before capture and let
redraws finish. No application clock override is necessary for these scenes.
