# Turn stream checks

The stream and stop checks use separate gateway recordings. Esc and Ctrl+C
replay the same stopped turn. The recorded gateway used a test worker in place
of the model call. The gateway still owned request admission, queue state, SSE
encoding, storage, and cancellation. The terminal program runs without a test
renderer. The replay does not need a provider or an API key.

## Run the checks

From the repository root, build the client and replay the recorded worlds.

```sh
CARGO_BUILD_JOBS=2 nice -n 10 cargo build -p tuidiff -p vis-tui
for size in 120x40 80x24; do
  export TUIDIFF_COLS=${size%x*} TUIDIFF_ROWS=${size#*x}
  for theme in dark light; do
    for scene in turn-stream turn-stop turn-ctrl-c; do
      apps/vis-tui/e2e/turn.sh "$scene" "$theme" "target/turn-checks/$size/$theme/$scene"
    done
  done
done
```

Use a new output directory for each run. These checks cover cells, not pixels
or terminal graphics protocol bytes. A terminal without graphics support shows
an image card in the text transcript. Live captures retain the spinner and
elapsed time. These cells can differ between two runs because they use the
system clock. Do not mask them in a comparison.

## Record a new turn world

Start a test gateway on a loopback port with an empty `VIS_HOME` for each
scenario and a workspace at `/tmp/tuidiff-turn/project`. Start `gateway record`
as in `TUIDIFF.md`. For `turn-stream`, set its output path to
`apps/vis-tui/e2e/worlds/turn-stream.json`. Then run from the repository root:

```sh
apps/vis-tui/e2e/turn.sh turn-stream dark target/record-stream http://127.0.0.1:17387
```

Stop both gateway processes before you record `turn-stop` with fresh state.
Use `turn-stop` and `target/record-stop` as the arguments to `turn.sh`, and
write the world to `apps/vis-tui/e2e/worlds/turn-stop.json`.
The checked-in recordings use `/private/tmp/tuidiff-turn/project`, which is the
canonical form of `/tmp/tuidiff-turn/project` on macOS.

For turn submissions and stops, a recorded stream line can name the most recent
request that came before it. Replay waits for that request rather than starting
the turn when the TUI connects. With `--timing`, the line also keeps its recorded
delay from that request. A world without request gates still uses its original
timing. A turn POST matches the request text and options, not the retry key.
Replay uses the client's new key in place of the recorded key in the response
and stream, so the client must still match its own turn to the gateway events.
