# Turn stream checks

The stream and stop checks use separate gateway recordings. Esc and Ctrl+C
replay the same stopped turn. The gateway
uses a test worker in place of the model call. The gateway still owns request
admission, queue state, SSE encoding, storage, and cancellation. The terminal
programs run without a test renderer. The fixture does not need a provider or
an API key.

## Run the checks

From `apps/vis-tui-rs`, build the Rust client and replay the recorded worlds.
Set `VIS_TUI_REFERENCE_ROOT` only if you compare against the [old client](REFERENCE.md).

```sh
CARGO_BUILD_JOBS=4 nice -n 10 cargo build -p tuidiff -p vis-tui
for size in 120x40 80x24; do
  export TUIDIFF_COLS=${size%x*} TUIDIFF_ROWS=${size#*x}
  for theme in dark light; do
    for scene in turn-stream turn-stop turn-ctrl-c; do
      out=target/turn-checks/$size/$theme/$scene
      ./e2e/turn.sh candidate "$scene" "$theme" "$out/candidate"
    done
  done
done
```

Use a new output directory for each run. These checks cover cells, not pixels
or terminal graphics protocol bytes. A terminal without graphics support shows
an image card in the text transcript. Live captures retain the spinner and
elapsed time. These cells can differ between two reference runs because they
use the system clock. Do not mask them in the comparison.

## Record a new turn world

The recorder uses the gateway fixture in the [pinned reference worktree](REFERENCE.md).
Use an empty `VIS_HOME` for each scenario. Start the fixture from that worktree's root:

```sh
export VIS_HOME=$(mktemp -d)
mkdir -p /tmp/tuidiff-turn/project
clojure -J-XX:TieredStopAtLevel=1 -J--enable-preview -J--enable-native-access=ALL-UNNAMED \
  -Sdeps '{:paths ["src" "resources" "target/vis-jail" "test" "apps/vis-tui/test"]}' \
  -M -m com.blockether.vis.tui.golden.tuidiff-turn 17383 /tmp/tuidiff-turn/project
```

Start `gateway record` as in `TUIDIFF.md`. For `turn-stream`, set its output
path to `e2e/worlds/turn-stream.json`. Then run:

```sh
./e2e/turn.sh reference turn-stream dark target/record-stream http://127.0.0.1:17387
```

Stop both gateway processes before you record `turn-stop` with fresh state.
Use `turn-stop` and `target/record-stop` as the arguments to `turn.sh`, and
write the world to `e2e/worlds/turn-stop.json`.
The checked-in recordings use `/private/tmp/tuidiff-turn/project`, which is the
canonical form of `/tmp/tuidiff-turn/project` on macOS.

For turn submissions and stops, a recorded stream line can name the most recent
request that came before it. Replay waits for that request rather than starting
the turn when the TUI connects. With `--timing`, the line also keeps its recorded
delay from that request. A world without request gates still uses its original
timing. A turn POST matches the request text and options, not the retry key.
Replay uses the new client's key in place of the recorded key in the response
and stream, so the client must still match its own turn to the gateway events.
