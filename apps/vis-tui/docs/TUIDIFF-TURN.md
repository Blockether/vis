# Turn stream checks

Replay drives the real TUI with a test worker in place of the model. Replay
needs no provider or key. The gateway handles admission, queueing, SSE,
storage, and cancellation.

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

Use a fresh output directory. Compare cells, including the spinner and elapsed
time on the live clock. Terminals without graphics show images as text cards.

## Record a new turn world

Use a fresh loopback gateway and `VIS_HOME` per world. Set the session root to
`/tmp/tuidiff-turn/project` (`/private/tmp/tuidiff-turn/project` on macOS).

| World | [`gateway record`](TUIDIFF.md#gateway-worlds) output | `turn.sh` scene and output directory |
|---|---|---|
| Stream | `apps/vis-tui/e2e/worlds/turn-stream.json` | `turn-stream`, `target/record-stream` |
| Stop (`Esc` and `Ctrl-C`) | `apps/vis-tui/e2e/worlds/turn-stop.json` | `turn-stop`, `target/record-stop` |

Run from the repo root while recording:

```sh
apps/vis-tui/e2e/turn.sh turn-stream dark target/record-stream http://127.0.0.1:17387
```

Stop the gateway and recorder before recording `turn-stop`.

| Replay rule | Effect |
|---|---|
| Stream lines | Can wait for a submit or stop. With `--timing`, delays start at that request for gated lines or at stream start otherwise. |
| Turn POST | Matches text and options. Replay copies the client's retry key to replies and SSE. The client still has to match its turn. |
