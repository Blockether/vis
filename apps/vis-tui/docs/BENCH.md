# Idle CPU benchmark

The idle benchmark runs the TUI against loopback replay at 120×40 with a dark background and scheme reports. Each 60-second sample starts three seconds after readiness without input. macOS `proc_pidinfo` gives user and system CPU time. Divide the delta by elapsed time (100% is one core). The runner also counts synchronized frames.

## Workloads

| Scene | Setup |
| --- | --- |
| Idle | Open Scratch pad in `session`. Keep the stream open and stop before the attach that needs a navigation key. |
| Turn | Submit `turn-stream` through ready and turn-start. Hold deltas and final result. Keep cancel visible. |
| Live panel | Open `live-motion`, hold its gated progress patch and leave the spinner and moving rows visible. |

Replay sends heartbeats and aliases optional query fields the native client omits. World files stay untouched.

## Results

Mac16,6 (M4 Max), macOS 27.2.1 (26B131), Rust 1.100.1, one sample per workload and release build. Baseline `34e5b09c6`. Concurrent builds limit precision.

| Workload | Before, CPU / frames | After, CPU / frames |
|---|---:|---:|
| Idle | 1.0912% / 0 | 0.00002% / 0 |
| Quiet turn | 1.0888% / 0 | 0.0142% / 722 |
| Live panel | 1.0994% / 810 | 0.0173% / 721 |

Darwin waits on `/dev/tty` with `select()`. Other Unix systems use `poll()`. Closing a socket wakes the input thread. Redirecting stdin still reads keys from the tty. In a five-second baseline sample, the tty thread spun in `poll()` or `read()` after `POLLNVAL` and `EAGAIN` while the foreground and Tokio slept. The 60-second idle run dropped from 655 ms to 0.010 ms CPU and 47,212 to 10 context switches.

The foreground runs retries and refreshes when due and draws on changes or moving scroll, turn, panel, team clock or notification. The turn spinner uses the shared wall-clock frame index at 80 ms. PTY scripts can set and advance that clock. Older terminals may need color queries.

## Repeat

Use macOS and `uv` from `apps/vis-tui`. Set `BEFORE` to the release binary at `34e5b09c6` and `OUT` to a fresh directory. Use `CARGO_BUILD_JOBS=2` when copying the build command.

```sh
CARGO_BUILD_JOBS=4 nice -n 10 cargo build --locked --release -p vis-tui -p tuidiff
mkdir "$OUT"
for scene in idle turn live; do
  bench/idle --client "$BEFORE" --scene "$scene" --out "$OUT/before-$scene"
  bench/idle --client target/release/vis-tui --scene "$scene" --out "$OUT/after-$scene"
done
```

Logs include CPU time, frame and context-switch counts, PTY and gateway output. The table uses the 60-second default.
