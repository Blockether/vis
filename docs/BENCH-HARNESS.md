# Harness latency on loopback

This test measures the work between a client request and a final answer. It does not
measure a model. A local provider sends a fixed SSE answer without a simulated delay.
There are no accounts, paid calls, or remote models. The client polls only for Vis
startup readiness, not for turns.

## Run

Use macOS, `uv`, Node for Pi, and installed Codex and Pi executables. Use separate
release builds for the two editions. A build with `--features full` also enables full
features in `vis-micro` if both binaries are built in one command.

```sh
export VIS_BUILD_JOBS=2
bin/build --release -p vis-gateway --no-default-features --bin vis-micro
bin/build --release -p vis-gateway --features full --bin vis
bin/test-env stage
bin/test-env stage --paths
```

The first printed directory contains the `runtimes` directory. The second is the
resource directory. Supply both paths. Do not reuse your personal Vis home.

```sh
tools/e2e/harness_bench.py \
  --vis-micro target/release/vis-micro --vis target/release/vis \
  --rust-runtimes "$rust_home/runtimes" --rust-resources "$rust_resources" \
  --codex "$(command -v codex)" --pi "$(command -v pi)" \
  --output /tmp/harness-results.json
```

Use `--products` or `--kinds` to run a subset. For a smoke test, add
`--runs 1 --text-turns 2 --tool-turns 2`.

## Method

- Three runs per product, with a rotation of the product order. Each run uses one
  new process, home, session root and persistent session for 300 sequential text turns,
  and a separate one for 100 sequential tool turns. There is no warm-up turn. Vis
  installs a copy of the selected runtime in each test home before the clock starts.
  The copy has time to pass the runtime's one-second digest cache guard.
- Vis reads `turn.completed` with the answer from a persistent gateway SSE stream.
  Codex uses the app server JSON-RPC `turn/start` and `turn/completed` events. Pi
  uses RPC `prompt` and `agent_end`. Each path first checks that the session is ready.
  Cold time starts at process launch and ends at the first final event; it includes
  session setup and first tool initialization, but not installation or OS file cache flushing.
- The first provider request contains the indexed prompt. Tool turns send one
  calculation (`py3` on Vis, a shell command on Codex and Pi) and must return `42`
  in the second request. The client checks the final text. The local model has a
  large context limit so a small context window does not stop the workload. The
  response token counts are fixed stub values, not estimates of the true input size.
- The JSON file contains each turn's latency, load, provider request bytes and item
  count, and monotonic timestamps at request arrival and response write. Provider
  time includes reading the body, parsing it, and writing the response. Overhead is
  the wall time minus the sum of those provider intervals. The remaining intervals
  are time to the first request, time between requests (including tool execution),
  and time after the last response. These include client and loopback transport costs.
- CPU is the difference of macOS process-tree counters just before and after each
  turn. The JSON reports the main process (`main_cpu_ms`) and its children
  (`child_cpu_ms`) separately. RSS is the sum of resident bytes in the live process
  tree at turn end, not the peak or the amount of unique memory. Shared pages can
  count twice. CPU can include
  reaped children but can miss work that does not reach these counters by the sample.
- Each table entry is a median of three run statistics. The p50 is the middle sample
  (or mean of the middle two); the p95 uses nearest rank. Slope is the least-squares
  fit to turn number, in ms per 100 turns. Load is the host's one-minute load average,
  not CPU utilization. A shared host and first-turn work can affect the fit.

## Results

macOS 27.2.1, arm64, shared host, 6 December 2026. Vis: `bad3686d`, default
runtime 0.5.58 from its lock.
The `vis` edition includes the inference code, but this test does not stage inference
models or call inference tools. Codex CLI 0.166.0 and Pi 0.80.10 use their standard
shell tools. These modes do not test terminal rendering, browser clients, or the
quality of a runtime sandbox. The tool turns exercise different runtime paths.

Latency and cold time are in ms. Slope is in ms per 100 turns. The second slope
excludes the first 20 turns to separate cold work from growth. Load is the range
from all three runs for that row; the JSON includes the load for each sample.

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

Median wall time in ms. Medians of the parts do not necessarily add up.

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

First 20 → last 20 turn medians. Request size sums both bodies on a tool turn.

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

- Both editions beat Codex for tool
  turns. They do not beat Codex for text or Pi for either workload.
- Vis does not have flat turn latency. In micro text turns, time before the
  first provider request rises from 16.8 to 30.2 ms across the two windows; time
  after the last reply rises from 2.8 to 6.6 ms. Full has a similar split. CPU
  per text turn almost doubles in both. The next measurement to take is a
  profile of request preparation and replay as history grows. The
  [SQLite turn-stat triggers](../contract/engine/resources/db/sqlite/schema.sql)
  also recompute session totals on turn writes. The time split does not assign
  the cost to a particular function.
- Request bytes grow for every product. For example, Vis text grows from 5.6
  to 39.2 KiB and Codex text grows from 42.2 to 132.1 KiB. Growing request bytes
  alone do not explain the slope: Codex and Pi text CPU stay close to flat.
- The negative all-turn slopes for Vis tool turns include worker startup in
  the first turn. After the first 20 turns, both editions have
  positive tool slopes. Vis tool time grows before the first request and
  between provider requests; the latter includes worker and tool processing.
- Median provider time is below 1 ms for every row. The main latency and slope
  differences are not model delays.

## Turn path follow-up

On the same arm64 Mac with macOS 27.2.0, the request and history changes in
`44595d17` reduced Vis overhead compared with `df4be7b7`. Each report uses three
runs with 300 text turns and 100 tool turns per product. The table gives the
median of the run medians in ms, after subtraction of provider time. The load
average at the start and end of runs was 27.0–46.7 for the baseline and 17.4–57.3
for the follow-up. Codex was 0.166.0,
and Pi was 0.73.1 in both reports.

| Product | Baseline text | Follow-up text | Baseline tool | Follow-up tool |
| --- | ---: | ---: | ---: | ---: |
| `vis-micro` | 58.67 | 37.66 | 122.76 | 88.85 |
| `vis` | 70.28 | 52.57 | 179.23 | 87.33 |
| Codex | 39.50 | 67.36 | 154.25 | 192.92 |
| Pi | 3.84 | 5.08 | 17.00 | 14.56 |

Both editions were below Codex in the follow-up report.
Pi remained faster. The change in the Codex control shows the variation on
this shared host. Do not compare these numbers with a different host or use the
follow-up as a CPU result.

A third report measured the local generation 28 build with the bounded
checkpoint catalog and SQL tail. This build is not on main. The harness and
control versions are the same. The load range was 17.7–32.7.

| Product | Text overhead (ms) | Tool overhead (ms) |
| --- | ---: | ---: |
| `vis-micro` | 43.67 | 109.38 |
| `vis` | 40.62 | 111.77 |
| Codex | 57.59 | 144.88 |
| Pi | 2.88 | 17.44 |

Both editions were below Codex. Pi was faster
in both workloads. The next tables give main process CPU separately.

Run the same loopback workload with `--runs 1` and set both turn counts to
5,080. Each workload uses one continuous session. The CPU numbers are medians
of the 100 turns that end at the stated turn number. The extra turns let the
last profile finish.
These are main process times. They do not include the runtime worker or model.

| Edition | Workload | Build | Turn 1,000 (ms) | Turn 5,000 (ms) |
| --- | --- | --- | ---: | ---: |
| Micro | Text | `df4be7b7` | 45.96 | 227.08 |
| Micro | Text | Local generation 28 and scope reads | 23.64 | 26.41 |
| Micro | Tool | `df4be7b7` | 185.91 | Not measured |
| Micro | Tool | Local generation 28 and checkpoint bounds | 42.53 | 44.49 |
| Full | Text | Local generation 28 and checkpoint bounds | 18.95 | 15.49 |
| Full | Tool | Local generation 28 and checkpoint bounds | 34.79 | 47.44 |

The Micro text CPU slope drops from +4.87 to +0.03 ms per 100 turns after
the first 20 turns. The Full text slope is -0.002 ms per 100 turns. The
generation 28 results are local diagnostics, not release results.
It includes incremental SQL turn statistics and a running-turn index, borrowed
requests and cached history, scope-only reads, deferred Council checkpoint
encoding, a bounded parsed configuration cache, and warm journal reservations.
The bounded checkpoint catalog and SQL tail reduce the Micro tool CPU slope
to +0.24 ms per 100 turns after the first 20. The Full tool slope in this
report is +0.08 ms per 100 turns. Both tool requests together
still grow from 721 to 3,752 KiB per turn across the two windows. The baseline
tool run has no window at turn 5,000.

Profiles on sessions with 900 or 4,900 saved fixture turns examine the late-turn
path without running the earlier tool calls. The session root and provider calls
are real, but this does not build the earlier tool checkpoint catalog. The
results are not estimates of continuous tool runs.

| Edition | Workload | CPU at 1,000 (ms) | CPU at 5,000 (ms) |
| --- | --- | ---: | ---: |
| Micro | Text | 24.18 | 25.91 |
| Micro | Tool | 48.42 | 57.33 |
| Full | Text | 24.44 | 24.89 |
| Full | Tool | 50.52 | 57.84 |

The profiles still show runtime directory verification, settings reads, journal
writes and, on tool turns, worker checkpoint catalog reads and writes. The Chat
request body still grows with the context because the provider takes the whole
request. These builds do not meet the 5 ms text and 15 ms tool CPU targets.

### Package watch, plan reuse, journal files and checkpoint flush

Four later changes cut the main process CPU of warm turns. Each build has
the local generation 28 commits and the change in its row, plus the rows
above it. Each row is the median of three interleaved 1,080-turn Micro
runs, at turn 1,000. The one-minute load was 8.9–18.9.

| Build | Text CPU (ms) | Tool CPU (ms) | Tool overhead (ms) |
| --- | ---: | ---: | ---: |
| Generation 28 base | 10.61 | 22.77 | 33.90 |
| Watch verified packages | 7.87 | 12.41 | 26.66 |
| Keep compiled SQL plans | 5.21 | 12.23 | 24.86 |
| Keep open journal files | 5.63 | 12.64 | 24.16 |
| Seal and flush checkpoints | 5.46 | 10.68 | 13.49 |

The journal row is in the run noise. One continuous 5,080-turn run of each
end build gave these CPU times:

| Build | Workload | Turn 1,000 (ms) | Turn 5,000 (ms) | Slope per 100 turns | Load |
| --- | --- | ---: | ---: | ---: | --- |
| Generation 28 base | Text | 9.03 | 8.88 | +0.016 | 9.8–13.3 |
| Generation 28 base | Tool | 21.34 | 20.61 | +0.029 | 6.3–11.3 |
| All four changes | Text | 3.96 | 5.81 | +0.028 | 5.4–5.9 |
| All four changes | Tool | 9.13 | 11.53 | +0.089 | 5.8–7.3 |

The tool CPU is below the 15 ms target. The text CPU is near the 5 ms target
but not always below it. These runs used the older runtime staging `ceba5595`.
The next section has Full results and the pinned runtime.

A kqueue vnode watch on each package entry replaces the metadata walk on
macOS. Linux uses inotify. Windows uses one `ReadDirectoryChangesW` request on
the package root and also checks the root identity. A file event
stream is not used on macOS: in a test with 80 in-place writes that kept the
modification time, the stream missed 79 and the vnode watch missed none.
The watch on 2,057 entries took 55.8 ms to start; a check took 0.1 ms.

### Main with generation 28, formatting and settings reuse

These runs use the same arm64 Mac with macOS 27.2.0. CPU is main process time.
Overhead is wall time less provider time. Each value is the median of the 100
turns that end at the stated turn.

Before `6d7f2a5b`, each tool turn started a second runtime worker to format the
tool source. The kept session worker now formats it. In 220 tool turns, three
interleaved runs, load 7.6–33.7, main CPU went from 32.85 to 8.28 ms, worker CPU
from 506.95 to 1.73 ms, and overhead from 580.93 to 9.73 ms.

The next table adds one change in each row. Each value is the median of three
interleaved 1,080-turn Micro runs, at turn 1,000, with runtime staging
`2c57a370` (runtime 0.5.63). The load was 5.1–13.0.

| Build | Text CPU (ms) | Tool CPU (ms) | Tool overhead (ms) |
| --- | ---: | ---: | ---: |
| `6d7f2a5b` | 4.25 | 10.66 | 12.96 |
| Reuse a settings read until a file changes | 4.47 | 8.29 | 9.59 |
| Finish a turn in one transaction | 3.91 | 8.03 | 9.35 |
| WAL checkpoint on a background thread | 3.94 | 8.04 | Not measured |
| Keep the rotated journal file open | 4.01 | 8.31 | Not measured |

The last two rows are not on main: they did not lower CPU. Three continuous
5,080-turn runs of each of the first and third builds gave a median tool slope
of +0.091 and +0.086 ms per 100 turns. The changes do not change the slope.

A settings read is kept only when each file time is more than 2 s old. Linux
keeps coarse file times, so two writes in one clock tick can have the same
stamp (`44a05890`).

The last table uses main at `44a05890` with the pinned runtime 0.5.64
(staging `855aebec`). The 1,000-turn values are the median of three
interleaved runs per edition, at load 3.7–6.0. The 5,000-turn values are
from one continuous 5,080-turn run per edition, at load 4.1–5.2. The slope is
the main CPU slope after turn 20.

| Edition | Workload | CPU at 1,000 (ms) | Overhead at 1,000 (ms) | CPU at 1,000 → 5,000 in one run (ms) | Slope per 100 turns |
| --- | --- | ---: | ---: | --- | ---: |
| Micro | Text | 3.64 | 3.54 | 3.55 → 4.07 | +0.016 |
| Micro | Tool | 7.06 | 8.24 | 6.88 → 9.72 | +0.070 |
| Full | Text | 3.68 | 3.53 | 3.57 → 4.08 | +0.018 |
| Full | Tool | 7.29 | 8.53 | 7.40 → 11.28 | +0.113 |

Both editions are below the 5 ms text and 15 ms tool targets at 1,000 and
5,000 turns. The tool CPU still grows. Each tool turn sends two provider
requests, and each request has the full history: 0.76 MB at turn 1,000 and
3.79 MB at turn 5,000. A Time Profiler comparison of turns near 1,000 and near
4,000 puts the growth in this request path. The parts are the body write to the
socket, a copy of the base request with all history messages for each
iteration, a scan of all message parts for media, the request build and the
request drop. The copy, the scan and the drop are about one third of the
growth. Startup and shutdown also run one SQL update for each turn receipt in
the store. That cost is not in the turn time.

### Settings and runtime package checks

The next build resolves internal built-in settings without the settings
catalog. On APFS it reads metadata in groups for directories with many entries.
It still checks the package files and the manifest before it reuses a digest.

These runs use generation 27 and runtime 0.5.58 on the same arm64 Mac with
macOS 27.2.0. The baseline is `b6384ab6`. The new build includes both changes.
For the short test, each build ran three sessions of 120 turns per edition
and workload. The table gives the median of the run medians over turns 21
through 120. CPU is main process time; overhead is wall time less provider
time. Load is the range across the runs. The tests ran at different loads, so
these are not controlled comparisons with Codex or Pi.

| Edition | Workload | Load before → after | Main CPU before → after (ms) | Overhead before → after (ms) |
| --- | --- | --- | ---: | ---: |
| Micro | Text | 12.9–15.2 → 22.6–24.1 | 17.36 → 16.56 | 19.64 → 17.46 |
| Micro | Tool | 12.8–15.1 → 21.8–24.0 | 38.07 → 33.00 | 73.74 → 48.89 |
| Full | Text | 10.9–12.7 → 21.5–23.8 | 13.46 → 11.95 | 16.37 → 11.76 |
| Full | Tool | 10.8–14.9 → 20.4–25.0 | 36.34 → 28.90 | 54.06 → 45.36 |

For each row, each build ran one continuous 1,080-turn Micro session. The table
reports medians for turns 901 through 1,000. Load is the range across the run.
CPU is main process time; overhead is wall time less provider time. Load was
different between the runs. In particular, do not attribute the tool wall time
difference to the changes: the two runs had almost the same main process CPU.

| Workload | Load before → after | Main CPU before → after (ms) | Overhead before → after (ms) |
| --- | --- | ---: | ---: |
| Text | 14.4–17.2 → 28.4–35.3 | 22.00 → 14.83 | 24.52 → 14.63 |
| Tool | 7.8–16.6 → 30.5–35.7 | 59.33 → 57.99 | 160.11 → 72.93 |

One run of the same 1,080-turn test on Full reported 20.36 ms text CPU and
69.15 ms tool CPU at turn 1,000. Overhead was 20.33 and 106.74 ms. Load was
18.1–19.4 and 14.2–28.9, respectively. There is no Full baseline for this test.

One separate continuous 5,080-turn Micro text run used the same build. Main
process CPU rose from 13.76 ms at turn 1,000 to 58.25 ms at turn 5,000. Overhead
rose from 13.67 to 61.64 ms. The CPU slope after turn 20 was +0.86 ms per 100
turns. Load was 12.4–25.4. This generation 27 build does not have flat text
turn time. It does not have a 5,000-turn Full or tool measurement.

A separate test of the metadata check used a staged package with 2,056 entries.
Each of three runs alternated 100 checks with each metadata reader. The median
main process CPU per check dropped from 7.44 to 5.55 ms at a one-minute load of
33.7–35.3. This test does not include the turn, the runtime, or a full package
hash.

In a separate in-memory SQLite test, the generation 27 turn-stat trigger took
3.66 ms at 1,000 turns and 21.29 ms at 5,000 turns. The generation 28 trigger
took 0.08 ms at both counts. The running-turn query took 0.51 and 3.05 ms in
generation 27, and 0.002 ms at both counts in generation 28. These are isolated
CPU costs, not estimates of total turn time. The generation 28 measurements
above are from a different build.

The profiles do not assign all remaining time to one operation. On the local
generation 28 Full build, nearly two thirds of the samples on the store thread
at a late text turn were in a SQLite WAL checkpoint sync. That is a wall time
observation, not a CPU cost. On tool turns, the worker and checkpoint path
remain on the reply path. The provider still gets the full Chat history. These
changes do not change the WAL or worker guarantees, do not meet the CPU targets,
and do not establish a flat slope at 5,000 turns.
