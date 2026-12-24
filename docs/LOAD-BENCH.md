# Load bench

`vis-bench load` measures what a person waits for while many sessions run. Use it before and
after a change of threads, store or streaming.

It starts a real gateway in a private temp home and talks HTTP and SSE to it, so a change
inside the gateway does not change the bench. The model is a local fixture. No call costs money.

## Run

```sh
cargo build --profile fast -p vis-gateway-server --bin vis
cargo build --profile fast -p vis-dev --bin vis-bench
target/fast/vis-bench load --vis target/fast/vis \
  --runtimes <runtime store> --resources <jail resources> --json new.json
target/fast/vis-bench load-compare old.json new.json
```

The `fast` profile is optimized and incremental. A small change builds in 2 to 4 s, and a
release in about 160 s. Its speed is near a release, but not the same: compare two `fast`
builds with each other, and take published numbers from a release build.

| Option | Use |
| --- | --- |
| none | 5 repeats with a window of 1 s for each cell, about 2 minutes |
| `--long` | All scenes with 1, 5, 20 and 40 sessions and a window of 5 s |
| `--busy` | Only the mixed scene, alone and beside 2 busy processes for each core |
| `--baseline <bin>` | Measure an older binary in turns with `--vis`, then compare |
| `--repeats N`, `--seed N` | Other repeats or another order |
| `--only a,b` | Only these cells, for example `mixed.20`. Use it to profile one of them |

`--baseline` is the best comparison: a slow minute of the computer slows both binaries.
Compare files only from the same computer and build profile. `tools/bench/load/` keeps the
runs of `36ca3dd8f`, from the time when one thread ran all sessions.

## Workload

The same seed gives the same plan and order. 45 sessions have a history before the first cell.
Each session starts its next turn when the last one ends.

| Scene | Sessions do |
| --- | --- |
| `stream` | One answer of 50 pieces, 12 ms apart, first piece after 100 ms |
| `tools` | Three steps with a tool call that prints 8 KB |
| `open` | No turns. 3 clients open 20 long sessions each second |
| `heavy` | One session streams a piece each ms and prints 60 KB. The numbers show only the others |
| `mixed` | Half `stream`, three of eight `tools`, one of eight heavy, and 2 opens each second |
| `busy`, `busy-nice` | `mixed` beside busy processes with nice 0 or 10, the priority of agent commands |

## Numbers

| Metric | Meaning |
| --- | --- |
| `probe_ms` | `/healthz` each 5 ms: how long the gateway needs to do anything at all |
| `list_ms`, `open_ms` | The session list each 100 ms, and the open of a long session |
| `text_ms` | From the time the model sends a piece to the time the client has it |
| `turn_extra_ms` | Turn time without the time that the model took |
| `turn_extra.<kind>_ms` | The same for `stream`, `tools` and `heavy` turns |
| `turn_start.<kind>_ms` | From the request of the client to the first model request |
| `turn_step.<kind>_ms` | From a model reply with a tool call to the next model request |
| `turn_end.<kind>_ms` | From the last model reply to the end of the turn |
| `model.requests`, `model.connections` | Requests that the model got, and new connections. A gateway that keeps its connections opens few |
| `store.work`, `store.reads` | Jobs of the store thread, and reads outside it: wait in the queue, then run |
| `cpu.*` | Cores used by the main thread, store threads, pool (worker threads and blocking jobs), whole gateway and its children |
| `stalls` | Log lines that say no gateway thread was free |

`probe`, `list` and `open` are open loop: a request that is due while the last one waits
counts from its planned time. So one stall of 500 ms gives 100 slow probes, not one.
They ask for gzip, as Companion does.

`VIS_STORE_METRICS=1` makes the gateway log the store times. The bench sets it. Each `Store jobs`
line of the gateway log also has `places`: the same times by the line of code that asked.

## Trust

- The first 400 ms of each cell do not count. Cells run in a mixed order in each repeat.
- A cell waits up to 10 s for a quiet computer. A repeat is invalid when other programs used
  more than a quarter of the cores: below that the numbers do not move. Cells with too few valid
  repeats run again, about 12 runs at most. The invalid ones stay in the JSON. Do not build or test
  while it runs.
- `load-compare` prints median, lowest and highest. It says `lower` or `higher` only when no
  repeat of one side lies in the range of the other. Else it says `no clear change`. It needs
  4 valid repeats on each side.
- p99 and max of a 1 s window come from few samples. Use `--long` to judge them.
- The JSON has the commit, profile, computer, seed, load and each repeat.

## What it does not show

- Real providers, TLS, compaction, MCP servers, language tools or a slow network.
- A large store. Use `vis-bench store` and `run` for that.
- The priority class of a service. The bench measures a gateway with the class of the terminal.
  On macOS a `launchd` job without `ProcessType` `Interactive` wakes later and runs slower.
