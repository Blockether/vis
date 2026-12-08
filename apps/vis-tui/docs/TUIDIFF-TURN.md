# Turn stream checks

Separate stream and stop recordings drive the real TUI. Esc and Ctrl+C share the stopped turn. The test worker replaces the model. The gateway handles admission, queue, SSE, storage and cancel. Replay needs no provider or key.

## Run the checks

From the repository root:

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

Use a fresh output directory. Compare cells. Images show text cards without graphics support. Keep the spinner and elapsed cells even if the live clock changes them.

## Record a new turn world

Use a fresh loopback gateway and `VIS_HOME` per scene at `/tmp/tuidiff-turn/project` (canonical macOS path `/private/tmp/tuidiff-turn/project`). Start [`gateway record`](TUIDIFF.md#gateway-worlds) with output `apps/vis-tui/e2e/worlds/turn-stream.json`. From the repo root:

```sh
apps/vis-tui/e2e/turn.sh turn-stream dark target/record-stream http://127.0.0.1:17387
```

Stop both gateways before recording `turn-stop` with fresh state. Pass `turn-stop` and `target/record-stop` to `turn.sh` and record `apps/vis-tui/e2e/worlds/turn-stop.json`.

A stream line can wait until the preceding submit or stop arrives. `--timing` keeps the delay from that request. Ungated worlds use original timing. Turn POST matches text and options. Replay substitutes the client's retry key in replies and SSE. The client must still match its own turn.
