# Idle CPU benchmark

This measures the terminal client, not the gateway or provider. The gateway replays
recorded traffic on loopback. The terminal has 120 columns and 40 rows, a dark
background, and support for terminal color-scheme reports. Each sample starts
three seconds after the scenario is ready and lasts 60 seconds. There is no
keyboard or mouse input during the sample. The runner reads the difference in
user and system CPU time from macOS `proc_pidinfo` and divides it by elapsed time.
100% is one CPU core. It also counts synchronized terminal frames.

## Workloads

- **Idle:** Open Scratch pad with the `session` world. There is no active turn.
  Stop before the attach that needs a navigation key. Keep the stream open.
- **Turn:** Submit the prompt from `turn-stream`. Keep the recorded ready and
  turn-start events, but do not send text deltas or the final result. The cancel
  control must stay visible for the full sample.
- **Live panel:** Open the panel from `live-motion`. Keep the recorded opening,
  but do not send the gated progress update. The spinner and the moving rows
  stay visible with no new gateway data.

The replay gateway sends normal heartbeat comments. The runner adds aliases
for the optional query fields that the native build does not send. It does not
change the recorded worlds on disk.

## Results

Mac16,6 (Apple M4 Max), macOS 27.2.1 (26B131), Rust 1.100.1, installed native
Clojure client 0.8.8. One sample per client and workload. Rust before is
`34e5b09c6`. Both Rust binaries use the release profile. The host ran builds
during the samples, so use these numbers to check for idle work, not to compare
active frame cost at high precision.

| Workload | Rust before, CPU / frames | Rust after, CPU / frames | Clojure native, CPU / frames |
|---|---:|---:|---:|
| Idle | 1.0912% / 0 | 0.00002% / 0 | 0.0023% / 0 |
| Quiet turn | 1.0888% / 0 | 0.0142% / 722 | 0.0299% / 684 |
| Live panel | 1.0994% / 810 | 0.0173% / 721 | 0.0512% / 678 |

On macOS, `poll()` reported `POLLNVAL` on `/dev/tty`. The old reader treated
that as a readable descriptor and tried `read()` again after `EAGAIN`.
A separate five-second sample found the tty thread in `read()` or `poll()`
while the foreground and Tokio workers slept. In the 60-second idle sample,
CPU time fell from 655 ms to 0.010 ms and context switches fell from 47,212
to 10. The fixed client waits with
`select()` on Darwin and `poll()` on other Unix systems. Closing a socket wakes
the input thread on exit. This keeps `/dev/tty` as the input even if standard
input is redirected.

The foreground schedules retries and refreshes only when they are due. It draws
on a state change or while a scroll, turn, live panel, team clock, or notification
moves. The active turn now advances at the reference's 80 ms paint cadence. Its
spinner uses the same wall-clock frame index. PTY scripts can still set and
advance the shared test clock. Legacy terminals without scheme reports can
still need color queries; the benchmark uses terminal scheme reports.

## Repeat

Use macOS and `uv`. From `apps/vis-tui-rs`, keep the release binary built at
`34e5b09c6` as `BEFORE` and the installed native client as `NATIVE`. Set `OUT`
to a new results directory.

```sh
CARGO_BUILD_JOBS=4 nice -n 10 cargo build --locked --release -p vis-tui -p tuidiff
mkdir "$OUT"
for scene in idle turn live; do
  bench/idle --client "$BEFORE" --scene "$scene" --out "$OUT/before-$scene"
  bench/idle --client target/release/vis-tui --scene "$scene" --out "$OUT/after-$scene"
  bench/idle --client "$NATIVE" --scene "$scene" --out "$OUT/native-$scene"
done
```

The output includes per-run CPU time, frame and context-switch counts, and PTY
and gateway logs. The 60-second default is used for the table.
