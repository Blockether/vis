# Idle CPU benchmark

The benchmark measures TUI CPU and synchronized frames during loopback replay.

| Setting | Value |
|---|---|
| Terminal | 120×40, dark background, scheme reports |
| Sample | 60 seconds by default, starting 3 seconds after readiness, without input |
| CPU | Change in user plus system CPU time from macOS `proc_pidinfo`, divided by elapsed time. 100% is one core. |

## Workloads

| Scene | Setup |
| --- | --- |
| Idle | Open Scratch pad in `session`. Keep the stream open and stop before the attach that needs a navigation key. |
| Turn | Submit `turn-stream` through ready and turn-start. Hold deltas and final result. Keep cancel visible. |
| Live panel | Open `live-motion`, hold its gated progress patch and leave the spinner and moving rows visible. |

Replay sends heartbeats. The runner adds aliases for optional query fields the
native client omits, in copies of the worlds.

## Results

Mac16,6 (M4 Max), macOS 27.2.1 (26B131), Rust 1.100.1. One sample per
workload and release build. Baseline `34e5b09c6`. Concurrent builds limit precision.

| Workload | Before, CPU / frames | After, CPU / frames |
|---|---:|---:|
| Idle | 1.0912% / 0 | 0.00002% / 0 |
| Quiet turn | 1.0888% / 0 | 0.0142% / 722 |
| Live panel | 1.0994% / 810 | 0.0173% / 721 |

| 60-second idle sample | Before | After |
|---|---:|---:|
| CPU time | 655 ms | 0.010 ms |
| Context switches | 47,212 | 10 |

In a 5-second baseline sample, the tty thread spun in `poll()` or `read()`
after `POLLNVAL` and `EAGAIN`. The foreground and Tokio slept.

| Current behavior | Details |
|---|---|
| Input | Darwin uses `select()` on `/dev/tty`. Other Unix systems use `poll()`. Closing a socket wakes the input thread. Keys still come from the tty with redirected stdin. |
| Foreground | Retries and refreshes when due. Draws on changes or to animate scroll, turns, panels, team clocks, or notifications. |
| Turn spinner | Uses the shared wall-clock frame index at 80 ms. [Set or advance that clock in PTY scripts](TUIDIFF.md#set-time-in-a-scenario). |
| Color | Older terminals may need color queries. |

## Repeat

Run on macOS with `uv` from `apps/vis-tui`. Set `BEFORE` to the release binary
at `34e5b09c6` and `OUT` to a fresh directory. When copying the build line,
set `CARGO_BUILD_JOBS=2` and add `--target-dir target`.

```sh
CARGO_BUILD_JOBS=4 nice -n 10 cargo build --locked --release -p vis-tui -p tuidiff
mkdir "$OUT"
for scene in idle turn live; do
  bench/idle --client "$BEFORE" --scene "$scene" --out "$OUT/before-$scene"
  bench/idle --client target/release/vis-tui --scene "$scene" --out "$OUT/after-$scene"
done
```

Logs include CPU time, frames, context switches, PTY output, and gateway output.
