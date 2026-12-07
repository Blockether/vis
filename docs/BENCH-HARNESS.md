# Harness latency on loopback

Measure request-to-answer overhead with fixed SSE responses from a local provider. The client polls startup readiness and streams turn results.

## Run

On macOS, install `uv`, Node, Codex and Pi. Build the two editions separately so `--features full` applies only to `vis`.

```sh
export VIS_BUILD_JOBS=2
bin/build --release -p vis-gateway --no-default-features --bin vis-micro
bin/build --release -p vis-gateway --features full --bin vis
bin/test-env stage
bin/test-env stage --paths
```

Use the first printed path for the test home containing `runtimes` and the second for resources.

```sh
tools/e2e/harness_bench.py \
  --vis-micro target/release/vis-micro --vis target/release/vis \
  --rust-runtimes "$rust_home/runtimes" --rust-resources "$rust_resources" \
  --codex "$(command -v codex)" --pi "$(command -v pi)" \
  --output /tmp/harness-results.json
```

Filter with `--products` or `--kinds`. For smoke, add `--runs 1 --text-turns 2 --tool-turns 2`.

## Method

| Measure | Method |
| --- | --- |
| Runs | Three per product, rotating order. Separate fresh processes, homes, workspaces and persistent sessions for 300 sequential text and 100 sequential tool turns. No warm-up turn. Vis copies the selected package before timing and waits out its 1 s digest cache guard. |
| Final event | After session readiness, Vis waits for `turn.completed` on its persistent gateway SSE stream. Codex uses app server JSON-RPC `turn/start` and `turn/completed`. Pi uses RPC `prompt` and `agent_end`. |
| Cold | Launch to first final event, including session setup and tool initialization. Keep OS file caches and exclude install time. |
| Requests | Check the indexed prompt in the first request, tool result `42` in the second and final text. Vis runs `py3`, Codex and Pi a shell command. The stub uses a large context limit and fixed token counts. |
| JSON | Per-turn latency, load, request bytes and item count. Monotonic timestamps mark arrival and response write. |
| Time | Provider includes body read, parse and response write. Overhead is wall time minus provider time. Split it before the first request, between requests (including tool execution) and after the last response, with client and loopback costs included. |
| CPU and RSS | CPU uses macOS tree counter deltas at turn boundaries. JSON splits `main_cpu_ms` and `child_cpu_ms`. CPU can include reaped children or miss work absent at sampling. End-of-turn RSS sums live processes and can double-count shared pages. |
| Stats | Tables use medians of three run statistics. p50 uses the middle sample or mean of the middle two. p95 uses nearest rank. Slope is least squares against turn number, in ms per 100 turns. Load is one-minute host load, including other jobs. |

## Results

6 December 2026, shared arm64 Mac, macOS 27.2.1. Vis `bad3686d` with locked runtime 0.5.58, Codex 0.166.0 and Pi 0.80.10. Full includes inference code. The run leaves out model packs, live calls, inference tools, client rendering and sandbox quality checks.

Times are in ms. Slope is ms per 100 turns, with a second fit after the first 20. Load covers all three runs for each row.

| Product | Workload | Load | All p50 / p95 | First 20 p50 / p95 | Last 20 p50 / p95 | Slope | Slope after 20 | Cold to answer |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| `vis-micro` | text | 12.1–15.9 | 30.6 / 47.0 | 19.9 / 34.7 | 37.1 / 56.7 | +7.2 | +9.0 | 448.8 |
| `vis-micro` | tool | 11.9–15.0 | 55.6 / 65.1 | 45.5 / 57.2 | 58.6 / 64.0 | -68.9 | +12.8 | 1691.7 |
| `vis` | text | 10.4–14.6 | 27.3 / 36.6 | 16.8 / 23.9 | 36.2 / 38.9 | +4.2 | +5.8 | 408.8 |
| `vis` | tool | 12.5–14.4 | 54.1 / 71.2 | 46.5 / 50.4 | 68.9 / 78.5 | -52.7 | +27.1 | 1628.8 |
| Codex | text | 10.6–13.3 | 16.6 / 24.2 | 16.2 / 22.4 | 16.4 / 18.4 | -0.8 | -0.6 | 544.5 |
| Codex | tool | 10.6–16.0 | 73.1 / 107.7 | 71.5 / 103.4 | 69.3 / 76.7 | -0.1 | -2.8 | 198.0 |
| Pi | text | 10.6–16.0 | 2.7 / 4.6 | 3.0 / 6.0 | 3.2 / 4.6 | -0.1 | +0.3 | 601.6 |
| Pi | tool | 10.6–16.0 | 10.8 / 16.5 | 10.2 / 12.2 | 11.6 / 13.5 | -0.1 | +2.6 | 606.2 |

### Time split

Medians in ms. Column medians can differ from their sum.

| Product | Workload | Provider | Overhead | Before provider | Between requests | After provider |
| --- | --- | --- | --- | --- | --- | --- |
| `vis-micro` | text | 0.20 | 30.4 | 24.9 | 0.00 | 5.0 |
| `vis-micro` | tool | 0.41 | 55.2 | 19.5 | 30.7 | 4.1 |
| `vis` | text | 0.17 | 27.1 | 22.5 | 0.00 | 4.4 |
| `vis` | tool | 0.41 | 53.6 | 18.8 | 31.0 | 4.0 |
| Codex | text | 0.48 | 16.1 | 11.3 | 0.00 | 4.8 |
| Codex | tool | 0.83 | 72.5 | 11.7 | 54.9 | 4.7 |
| Pi | text | 0.15 | 2.6 | 2.2 | 0.00 | 0.36 |
| Pi | tool | 0.42 | 10.3 | 2.6 | 7.1 | 0.59 |

### CPU, RSS and request size

First 20 and last 20 turn medians. Tool request size sums both bodies.

| Product | Workload | CPU (ms) | Tree RSS (MiB) | Request (KiB) |
| --- | --- | --- | --- | --- |
| `vis-micro` | text | 19.0 → 37.4 | 21.4 → 34.2 | 5.6 → 39.2 |
| `vis-micro` | tool | 34.9 → 49.2 | 85.7 → 93.5 | 16.6 → 76.2 |
| `vis` | text | 17.1 → 36.4 | 22.1 → 35.9 | 5.6 → 39.2 |
| `vis` | tool | 37.2 → 57.0 | 85.3 → 93.3 | 16.6 → 76.2 |
| Codex | text | 23.0 → 22.4 | 99.4 → 114.8 | 42.2 → 132.1 |
| Codex | tool | 53.2 → 50.8 | 109.9 → 120.9 | 92.8 → 211.2 |
| Pi | text | 2.2 → 1.9 | 169.5 → 220.5 | 6.9 → 47.4 |
| Pi | tool | 7.6 → 7.8 | 176.4 → 217.5 | 19.2 → 84.3 |

## What grows

Vis tool medians beat Codex. Codex text and both Pi workloads were faster. Provider medians stayed below 1 ms.

| Measure | Observation |
| --- | --- |
| Vis text | Micro time before the first request rose from 16.8 to 30.2 ms and after the last response from 2.8 to 6.6 ms. Full was similar. CPU nearly doubled in both editions. The timing leaves request prep, history and [SQLite turn-stat triggers](../contract/engine/resources/db/sqlite/schema.sql) to profiling. |
| Vis tools | Worker startup pulls the all-turn fit down. After turn 20, both editions slope up before the first request and between requests. |
| Request size | Grew in every product. Codex and Pi text CPU stayed close to flat. |

## Turn path follow-up

Same arm64 Mac, macOS 27.2.0, Codex 0.166.0 and Pi 0.73.1. Three runs of 300 text and 100 tool turns per product. Median overhead in ms.

| Report | Vis build | Host load |
| --- | --- | --- |
| Baseline | `df4be7b7` | 27.0–46.7 at start and end |
| Follow-up | `44595d17`, request and history changes | 17.4–57.3 at start and end |
| Local generation 28 | Bounded checkpoint catalog and SQL tail | 17.7–32.7 |

| Product | Baseline text | Follow-up text | Baseline tool | Follow-up tool |
| --- | ---: | ---: | ---: | ---: |
| `vis-micro` | 58.67 | 37.66 | 122.76 | 88.85 |
| `vis` | 70.28 | 52.57 | 179.23 | 87.33 |
| Codex | 39.50 | 67.36 | 154.25 | 192.92 |
| Pi | 3.84 | 5.08 | 17.00 | 14.56 |

| Product | Text overhead (ms) | Tool overhead (ms) |
| --- | ---: | ---: |
| `vis-micro` | 43.67 | 109.38 |
| `vis` | 40.62 | 111.77 |
| Codex | 57.59 | 144.88 |
| Pi | 2.88 | 17.44 |

For continuous runs, use `--runs 1` and 5,080 turns per workload, one session each. Report main process CPU over the 100 turns ending at each point. Extra turns let the profile finish.

| Edition | Workload | Build | Turn 1,000 (ms) | Turn 5,000 (ms) |
| --- | --- | --- | ---: | ---: |
| Micro | Text | `df4be7b7` | 45.96 | 227.08 |
| Micro | Text | Local generation 28 and scope reads | 23.64 | 26.41 |
| Micro | Tool | `df4be7b7` | 185.91 | Not measured |
| Micro | Tool | Local generation 28 and checkpoint bounds | 42.53 | 44.49 |
| Full | Text | Local generation 28 and checkpoint bounds | 18.95 | 15.49 |
| Full | Tool | Local generation 28 and checkpoint bounds | 34.79 | 47.44 |

| CPU slope after turn 20 (ms per 100 turns) | Baseline | Local generation 28 |
| --- | ---: | ---: |
| Micro text | +4.87 | +0.03 |
| Full text | — | -0.002 |
| Micro tool | — | +0.24 |
| Full tool | — | +0.08 |

Generation 28 includes incremental SQL stats, a running-turn index, borrowed requests, cached history, scope-only reads, deferred Council checkpoint encoding, a bounded parsed settings cache and warm journal reservations. The two tool requests grew from 721 to 3,752 KiB per turn.

Saved-fixture profiles use 900 or 4,900 saved turns, a real project folder and provider calls. They skip earlier tool calls and their checkpoint catalog.

| Edition | Workload | CPU at 1,000 (ms) | CPU at 5,000 (ms) |
| --- | --- | ---: | ---: |
| Micro | Text | 24.18 | 25.91 |
| Micro | Tool | 48.42 | 57.33 |
| Full | Text | 24.44 | 24.89 |
| Full | Tool | 50.52 | 57.84 |

Profiles showed runtime verification, settings reads, journal writes, and tool checkpoint reads and writes. The Chat provider receives the full history. These runs missed 5 ms text and 15 ms tool CPU.

### Package watch, plan reuse, journal files and checkpoint flush

Each row adds a change to the row above. Median of three interleaved 1,080-turn Micro runs at turn 1,000, load 8.9–18.9.

| Build | Text CPU (ms) | Tool CPU (ms) | Tool overhead (ms) |
| --- | ---: | ---: | ---: |
| Generation 28 base | 10.61 | 22.77 | 33.90 |
| Watch verified packages | 7.87 | 12.41 | 26.66 |
| Keep compiled SQL plans | 5.21 | 12.23 | 24.86 |
| Keep open journal files | 5.63 | 12.64 | 24.16 |
| Seal and flush checkpoints | 5.46 | 10.68 | 13.49 |

One continuous 5,080-turn run per end build, runtime staging `ceba5595`. Open-file journal results were within run variation.

| Build | Workload | Turn 1,000 (ms) | Turn 5,000 (ms) | Slope per 100 turns | Load |
| --- | --- | ---: | ---: | ---: | --- |
| Generation 28 base | Text | 9.03 | 8.88 | +0.016 | 9.8–13.3 |
| Generation 28 base | Tool | 21.34 | 20.61 | +0.029 | 6.3–11.3 |
| All four changes | Text | 3.96 | 5.81 | +0.028 | 5.4–5.9 |
| All four changes | Tool | 9.13 | 11.53 | +0.089 | 5.8–7.3 |

| Watch | Behavior |
| --- | --- |
| macOS | kqueue vnode watch per entry. In 80 in-place writes with the same mtime, the file event stream missed 79 and the vnode watch caught all 80. Setup took 55.8 ms for 2,057 entries, then 0.1 ms per check. |
| Linux | inotify. |
| Windows | One `ReadDirectoryChangesW` on the package root, plus a root identity check. |

### Main with generation 28, formatting and settings reuse

Same Mac, macOS 27.2.0. CPU is main process time unless marked worker CPU. Medians use the last 100 turns at each point.

At `6d7f2a5b`, the session worker took over source formatting from a second worker. Three interleaved runs of 220 tool turns at load 7.6–33.7 gave these medians.

| Measure | Before (ms) | With reuse (ms) |
| --- | ---: | ---: |
| Main CPU | 32.85 | 8.28 |
| Worker CPU | 506.95 | 1.73 |
| Overhead | 580.93 | 9.73 |

Cumulative changes at turn 1,000 of three interleaved 1,080-turn Micro runs. Runtime 0.5.63, staging `2c57a370`, load 5.1–13.0.

| Build | Text CPU (ms) | Tool CPU (ms) | Tool overhead (ms) |
| --- | ---: | ---: | ---: |
| `6d7f2a5b` | 4.25 | 10.66 | 12.96 |
| Reuse a settings read until a file changes | 4.47 | 8.29 | 9.59 |
| Finish a turn in one transaction | 3.91 | 8.03 | 9.35 |
| WAL checkpoint on a background thread | 3.94 | 8.04 | Not measured |
| Keep the rotated journal file open | 4.01 | 8.31 | Not measured |

The last two trials stayed off main after CPU failed to fall. Three continuous 5,080-turn runs each of the first and third builds gave median tool slopes of +0.091 and +0.086 ms per 100 turns.

`44a05890` caches a settings read only when every file stamp is over 2 s old. Coarse Linux times can give two writes the same stamp. With runtime 0.5.64 (staging `855aebec`), the 1,000-turn values use three interleaved runs at load 3.7–6.0. The 5,000-turn values use one 5,080-turn run at load 4.1–5.2. CPU slopes start after turn 20.

| Edition | Workload | CPU at 1,000 (ms) | Overhead at 1,000 (ms) | CPU at 1,000 → 5,000 in one run (ms) | Slope per 100 turns |
| --- | --- | ---: | ---: | --- | ---: |
| Micro | Text | 3.64 | 3.54 | 3.55 → 4.07 | +0.016 |
| Micro | Tool | 7.06 | 8.24 | 6.88 → 9.72 | +0.070 |
| Full | Text | 3.68 | 3.53 | 3.57 → 4.08 | +0.018 |
| Full | Tool | 7.29 | 8.53 | 7.40 → 11.28 | +0.113 |

Both editions meet 5 ms text and 15 ms tool CPU at 1,000 and 5,000 turns. Both tool requests send the full history (0.76 MB at turn 1,000 and 3.79 MB at turn 5,000). Profiles near turns 1,000 and 4,000 showed socket writes, request copying, media scans, request build and drop. Copy, scan and drop account for about one third of the growth. Startup and shutdown each run a SQL update per stored turn receipt outside the timed turn.

### Settings and runtime package checks

Generation 27, runtime 0.5.58, same Mac and macOS 27.2.0. The build after `b6384ab6` resolves built-in settings outside the catalog and batches metadata reads in large APFS directories. It still checks files and the manifest before reusing a digest.

Short runs used three 120-turn sessions per build, edition and workload. Values are medians of run medians over turns 21–120. CPU is main process time. Load varies between runs.

| Edition | Workload | Load before → after | Main CPU before → after (ms) | Overhead before → after (ms) |
| --- | --- | --- | ---: | ---: |
| Micro | Text | 12.9–15.2 → 22.6–24.1 | 17.36 → 16.56 | 19.64 → 17.46 |
| Micro | Tool | 12.8–15.1 → 21.8–24.0 | 38.07 → 33.00 | 73.74 → 48.89 |
| Full | Text | 10.9–12.7 → 21.5–23.8 | 13.46 → 11.95 | 16.37 → 11.76 |
| Full | Tool | 10.8–14.9 → 20.4–25.0 | 36.34 → 28.90 | 54.06 → 45.36 |

Continuous Micro measurements are medians for turns 901–1,000 of one 1,080-turn run per build and workload. Tool CPU was close across runs despite different load and overhead.

| Workload | Load before → after | Main CPU before → after (ms) | Overhead before → after (ms) |
| --- | --- | ---: | ---: |
| Text | 14.4–17.2 → 28.4–35.3 | 22.00 → 14.83 | 24.52 → 14.63 |
| Tool | 7.8–16.6 → 30.5–35.7 | 59.33 → 57.99 | 160.11 → 72.93 |

| Additional run | Window | Main CPU (ms) | Overhead (ms) | Load |
| --- | --- | ---: | ---: | --- |
| Full text, 1,080 turns | At 1,000 | 20.36 | 20.33 | 18.1–19.4 |
| Full tool, 1,080 turns | At 1,000 | 69.15 | 106.74 | 14.2–28.9 |
| Micro text, 5,080 turns | At 1,000 → 5,000 | 13.76 → 58.25 | 13.67 → 61.64 | 12.4–25.4 |

Full had no baseline in the long comparison. The continuous Micro text run had a CPU slope of +0.86 ms per 100 turns after turn 20. There were no 5,000-turn Full or tool samples for generation 27.

| Isolated test | Before (ms) | After (ms) |
| --- | ---: | ---: |
| Metadata, 2,056 entries | 7.44 | 5.55 |
| SQLite turn-stat trigger, 1,000 / 5,000 turns | 3.66 / 21.29 | 0.08 / 0.08 |
| SQLite running-turn query, 1,000 / 5,000 turns | 0.51 / 3.05 | 0.002 / 0.002 |

Metadata CPU is the median per check over three runs alternating 100 checks per reader, load 33.7–35.3. It excludes turns and full package hashes. The in-memory SQLite test compares generations 27 and 28.

On local generation 28 Full, SQLite WAL checkpoint sync accounted for nearly two thirds of store-thread samples in a late text turn. This is wall time. Tools still wait for worker and checkpoint work and send full Chat history. The settings and metadata changes keep the WAL and worker guarantees and miss the CPU targets.
