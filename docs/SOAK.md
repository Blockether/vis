# Gateway soak test

This test checks two release processes under mixed loopback load. It does
not use provider accounts or model packs. It does not start the installed
Vis gateway or open its home directory.

## Run the test

Use a local native archive from [bin/release](RELEASE.md), with the stock
session and extension runtime for the host. The test verifies an archive
before it starts the gateway. Run the short check in about one minute:

```sh
uv run --no-project tools/e2e/test_soak.py
tools/e2e/soak.py /path/to/vis-micro.tar.gz --quick \
  --output target/soak/quick.json
```

`bin/check` does not run this short check. For the long check, omit
`--quick`. The defaults are 30 minutes of load for `vis-micro` and 15 for
`vis`, plus setup, idle checks and restart. Use `--seconds` for a different
load time and `--clients` for a different number of concurrent clients.
Keep the JSON report; it includes partial results if a check fails.

You can also use a stripped local build. Build each edition separately
with `VIS_BUILD_JOBS=2 bin/build --release`. Use
`-p vis-gateway --bin vis-micro --no-default-features` for micro and
`-p vis-gateway --bin vis --features full` for full. Supply `--binary`,
`--edition`, `--resources` and `--runtimes` if the paths are not the
local defaults (`target/release`, `target/soak/resources` and
`target/soak/runtimes`). Give `--commit` the full build commit if it is
not your current HEAD. Use the pinned jail files and packages, not
files from an installed Vis home. If you have the prepared runtime
inputs from `bin/golden stage` and the SDK suite, copy them into the
stage. Put the full edition's inference libraries under `resources/inference`.

## Method

- The test copies the runtime packages and makes new `HOME`, `VIS_HOME`,
  scratch, store, workspaces, token and loopback ports under `$TMPDIR`.
  The provider is a separate loopback HTTP server in the test client.
- Three clients start a batch every four seconds by default. Each creates
  a session and runs one text turn, one cancelled turn and one jailed
  evaluation. The client forks the completed text turn and deletes the
  child. The provider sends the first stream frame and then waits for the
  client to cancel. The evaluation must show `42` in the tool trace.
- Two subscribers start before each cycle. One reads the live stream;
  the other does not read turn frames until all three turns finish. They
  read through a title update, then disconnect. Both streams and replay
  must give exactly one correct terminal event for each turn. The client
  deletes the session and checks that the session workers exit and the
  saved native checkpoint file is gone. After each batch, all workers
  for its sessions must exit and leave no session scratch directories.
- On each boot a project extension starts a jailed worker. A separate
  session runs a tool, waits for its worker to exit after six seconds of
  idle time, then runs the tool again with a fresh worker. The reaper
  runs every 250 ms. The test deletes this session and checks that the
  new worker exits. After idle exit or delete, its scratch directory
  must be gone. The project extension worker can stay live until gateway
  shutdown. No package workers or session scratch can remain after shutdown.
- Halfway through the run the test drains a turn that is waiting for
  input. It stops the gateway, reopens the same store, answers the new
  input request and checks the saved trace and completion. Each gateway
  must stop cleanly and leave a checkpointed database.
- The sampler records gateway and process tree RSS, gateway open file
  descriptors and threads, live descendants, session scratch directory
  count, SQLite and WAL files, event journal bytes, and `/metrics`
  aggregates every ten seconds and at both load boundaries. It does not
  run a SQL checkpoint.
  A changed WAL header generation or a live truncation is evidence of
  WAL reuse. A WAL at or above 1,000 pages without reuse fails the check.
- A slope check uses all pairwise slopes in the last two thirds of each
  boot and takes their median. The medians of the three time groups in
  this window must not increase by a material amount with a matching
  fitted increase. Limits are 4 MiB or 5% for gateway RSS (whichever is
  larger), 8 MiB or 8% for tree RSS, three descriptors, and two threads.
  A short run can have too few samples for a slope. HTTP errors, lost
  or duplicate terminal events, and surviving workers fail the test.

## Results

The host was Mac16,6 (arm64, 14 CPU cores, 36 GiB memory), with macOS
27.2.1 (26B131). Both stripped builds used stable Rust 1.100.1 and
`VIS_BUILD_JOBS=2`. The build under test was `6510d016`; the before
build was `eadf5e86`. The test used the locked session package 0.5.58,
the pinned jail, and staged inference libraries for the full edition.
It did not load a model pack.

| Executable | Before (bytes) | After (bytes) | Change (bytes) |
| --- | ---: | ---: | ---: |
| `vis-micro` | 8,116,432 | 8,116,448 | +16 |
| `vis` | 9,397,984 | 9,397,984 | 0 |
| Browser boot (gzip) | 399,699 | 399,699 | 0 |

Both short runs passed 54 mixed turns with three clients. The elapsed
time was 56.2 s for micro and 55.4 s for full. Each run checked one
parked turn across a restart. These runs are too short for the slope
check.

The long runs measure mixed turns only. They do not include the idle
or restart checks in the turn totals or latencies. Load average is the
one-minute host value at the start, the highest sample, and the end.

| Edition | Load time | Total elapsed | Turns | Host load start / peak / end |
| --- | ---: | ---: | ---: | ---: |
| `vis-micro` | 30 min | 1,860.0 s | 3,843 | 27.60 / 108.73 / 18.13 |
| `vis` | 15 min | 941.6 s | 2,034 | 18.13 / 38.88 / 26.34 |

| Edition | Turns of each type | Text p50 / p95 (ms) | Tool p50 / p95 (ms) | Cancel p50 / p95 (ms) |
| --- | ---: | ---: | ---: | ---: |
| `vis-micro` | 1,281 | 50.6 / 241.0 | 1,534.3 / 4,279.0 | 34.4 / 171.3 |
| `vis` | 678 | 48.3 / 139.2 | 1,745.5 / 2,663.3 | 34.3 / 81.3 |

The next table shows the first, last and highest sample on each boot.
The project extension accounts for the one child at the load boundaries.
Up to three session workers ran at the same time. No shutdown left a
worker or a scratch directory.

| Edition | Boot | Gateway RSS (MiB) | Tree RSS (MiB) | File descriptors | Threads | Children |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| `vis-micro` | 1 | 19.8 / 23.6 / 30.3 | 50.5 / 36.0 / 231.2 | 23 / 24 / 50 | 8 / 11 / 31 | 1 / 1 / 4 |
| `vis-micro` | 2 | 14.5 / 29.5 / 32.3 | 26.8 / 41.8 / 230.1 | 23 / 24 / 57 | 8 / 10 / 30 | 1 / 1 / 4 |
| `vis` | 1 | 28.3 / 36.0 / 36.6 | 78.1 / 48.5 / 271.1 | 23 / 24 / 57 | 8 / 11 / 30 | 1 / 1 / 4 |
| `vis` | 2 | 27.3 / 34.0 / 35.8 | 70.5 / 46.4 / 264.2 | 23 / 24 / 52 | 8 / 10 / 30 | 1 / 1 / 4 |

| Edition | Boot | Gateway RSS slope (MiB/min) | Tree RSS slope (MiB/min) | Descriptor slope (/min) | Thread slope (/min) |
| --- | ---: | ---: | ---: | ---: | ---: |
| `vis-micro` | 1 | −0.12 | +0.29 | 0.00 | +0.16 |
| `vis-micro` | 2 | +0.25 | +0.19 | 0.00 | 0.00 |
| `vis` | 1 | +0.51 | -1.46 | 0.00 | 0.00 |
| `vis` | 2 | +0.23 | +0.25 | 0.00 | 0.00 |

| Edition | Boot | SQLite high (bytes) | WAL high (bytes) | Event journal high (bytes) | Store high (bytes) |
| --- | ---: | ---: | ---: | ---: | ---: |
| `vis-micro` | 1 | 1,228,800 | 4,358,992 | 13,106 | 5,620,816 |
| `vis-micro` | 2 | 1,671,168 | 4,358,992 | 7,303 | 6,070,231 |
| `vis` | 1 | 987,136 | 4,338,392 | 16,386 | 5,365,599 |
| `vis` | 2 | 1,220,608 | 4,334,272 | 16,188 | 5,594,951 |

Both editions reused the WAL on each boot. The WAL and shared-memory
files were absent after each shutdown. No slope exceeded the failure
criterion. At the end of each boot, micro had 667 and 617 entries in its
usage map, and full had 340 and 341.

After the layout and fork changes in `595a46dc`, the two-job `bin/check`
passed on `4fb77af0`. The macOS quick checks each passed 54
mixed turns again, in 57.9 s for micro and 61.1 s for full. These checks
include removal of the fork checkpoint history. The stripped binaries
were 8,149,856 bytes for micro and 9,448,000 bytes for full. Browser boot
was 400,294 bytes with gzip. These are measurements of the new base and
the soak changes together, not a second set of long macOS runs.

The Linux arm64 Micro build started in the existing Podman image with
the locked session package and jail. The test ran as a non-root user
with no external network. The VM had 51 GiB free before the attempt.
Gateway startup passed, but the confined extension tool could not
mount `/proc`. A separate bubblewrap probe reproduced the permission
error. The test stopped before any mixed turns. The 15-minute Linux run
is not verified. The test did not change the jail or container policy.

### Linux arm64 mixed soak

Gateway `734ec383` passed a 600-second mixed Micro load in the [rootless
Ubuntu 22.04 proof](receipts/linux-podman.md). It used the verified local
`0.0.2-linux-check` archive and the unmodified stock jail. The load used
three clients and two gateway boots. It finished 249 text, 249 tool, and
249 cancelled turns and took 654.078 seconds including setup and restart.
There was no live provider call.

| Operation | p50 (ms) | p95 (ms) |
| --- | ---: | ---: |
| Text | 887 | 1,600 |
| Tool | 2,892 | 3,780 |
| Cancel | 1,247 | 1,632 |

Both boots reused the WAL and left no WAL or shared-memory file after
shutdown. The test checked idle cleanup on each boot and restored and
answered one parked turn. Gateway RSS slopes were +1.03 and +0.96 MiB/min;
file descriptor and thread slopes were zero. No slope exceeded the test
limit. The separate released worker lifetime test passed too: both scoped
workers stopped with the gateway. This is a bounded fixture run on a
shared VM, not a Linux production soak or native x64 benchmark.

### Linux x64 mixed soak

Gateway `cdfd2662` tried the same 600-second Micro load with the verified
`0.0.2-linux-check` x64 archive and the stock jail under Rosetta. It
stopped during the first boot after 76.318 seconds. Three clients
completed five text, five tool and five cancellation turns before the
report stopped. The loopback client raised `BrokenPipeError` when it sent
a GET request for a turn status. This result does not identify why the
connection closed. No restart, parked turn or slope check completed.
The independent released worker-lifetime test passed; this does not
make the first soak a pass.

A repeat with the same archive passed. Three clients finished
87 text, 87 tool, and 87 cancelled turns in 703.653 seconds, including
setup and restart. Both boots reused the WAL and finished with no WAL
or shared-memory file. The restart restored one parked turn. All slope
and worker-cleanup checks passed. Gateway RSS slopes were -0.43 and +0.30
MiB/min. File descriptor slopes were zero and -0.55/min; thread slopes
were zero. These timings include translation and shared VM load.

| Operation | p50 (ms) | p95 (ms) |
| --- | ---: | ---: |
| Text | 2,821 | 4,559 |
| Tool | 7,718 | 9,437 |
| Cancel | 4,218 | 4,943 |

## Failures found by the test

The shared Mac reached its process limit. One run could not start the
process scanner. The test stopped, but its cleanup tried to start the
same scanner before it signalled the gateway. The gateway and one
extension worker stayed live. Both test processes were stopped.
`04d8ce6c` adds the failing cleanup test and stops the gateway before
it starts the scanner. Another run stopped when the jail could not
start a tool worker at the same host limit. The test did not retry the
turn or extend the timeout.

The first longer run left one native checkpoint file for each completed
tool session, even after `DELETE` succeeded. The quick check reproduced
this with a stock worker. After the fork update, the gateway also left
checkpoint history directories. In `840ccf87`, the store removes both
formats for each deleted session. The store writer controls both
checkpoint publication and deletion.
The regression checks that release keeps a checkpoint and that a late
capture cannot publish it after deletion.

The next run left the worker scratch directory after the worker exited.
Each directory kept about 3.7 MiB, mostly compiled bytecode. After about
300 cycles, scratch used about 1.1 GiB. The quick check reproduced this
after the idle worker exited. In `1af04212`, the launcher and the tool
dispatcher share ownership of the scratch directory. The last owner
removes it. This also cleans scratch when worker setup fails.

One later trial stopped on a broken pipe. The test did not retry the
request. `340aeec0` adds the call stack to the report so another failure
can identify the operation. `df6c47f3` also reports the extension
installer's error text when installation fails.

A complete micro run then failed the thread slope on its second boot.
The three medians after warm-up were 13, 14 and 16 threads. Process
samples showed idle blocking threads in the host pool. Periodic file
scans can keep more than one of those threads live after a burst. The
focused check used the same blocking thread after three idle seconds.
`1f7dc553` sets a one-second idle lifetime. It does not change request
timeouts or the slope check.

## Limits

This is one synthetic workload, not an unattended production receipt.
The lagging reader is not a test of a saturated TCP receive buffer. Forks
select a turn before the first runtime checkpoint, so this load does
not check whether a fork restores worker state. The restart is a
planned process restart, not a process crash, host failure or power
loss. Ten-second RSS samples can miss short peaks and can count shared
pages twice. The test does not run inference, invoke live providers, or
cover production network failures and concurrent host workloads.

`/metrics` keeps one usage summary per session for the life of a gateway
process, including deleted sessions.
The report stores the size of that map as `per_session_count`, not all
session IDs. The slope check does not bound the number of summaries.
Cancelled turns count towards `turns_failed`; this metric does not decide
whether a cancellation passed the test.

## Browser soak

Build each browser edition with `VIS_BUILD_JOBS=2 bin/web-package` and
`VIS_BUILD_JOBS=2 bin/web-package --full`. Use a new browser profile and a
loopback provider. Do not select a model pack or a runtime package for
this test. Use `--full` on the test command for `vis`:

```sh
VIS_SOAK_SAMPLE_TURNS=40 node web/browser-soak.mjs --long --retained
VIS_SOAK_SAMPLE_TURNS=40 node web/browser-soak.mjs --long --churn
```

Each cycle completes three turns and cancels one. One completed turn
waits in the queue until the prior turn settles. The retained run keeps
one session. The churn run creates one session per cycle, writes one
16 KiB workspace row through the storage port, then deletes the session.
The package test separately checks an active and an idle interpreter
through the normal runtime port. The soak does not measure a package's
memory or issue any provider calls outside its fixture.

The report samples OPFS bytes for each directory, each SQLite database's
page size, page and free page counts, and row counts for each table. It
also separates event, workspace, prompt cache, checkpoint and queued
payload bytes. Directory totals include their child directories; do not
add them. In Chromium, CDP reports used JS heap and allocated Wasm
linear memory for the page, gateway worker and storage worker. Used heap
varies with garbage collection. Wasm allocation can reuse memory but
cannot shrink. Firefox and WebKit have no equivalent CDP sample in this
harness. Set `VIS_SOAK_SECONDS=45` and use `VIS_BROWSER` and
`VIS_PLAYWRIGHT` as in [Browser builds](BROWSER.md) for a short run.

The first sample follows one warm-up turn. The middle sample follows the
first complete cycle at or after half the time. Churn also samples after
the same number of cycles again, even if this occurs before the time
limit. Each cycle has the same file and request sizes. The last sample
follows the first complete cycle that meets the time and turn limits.

### Retention rules

- Like native, deleting a session removes its live turn and event state.
  The browser also deletes the session's event journal and private files.
  The next storage boot collects these rows if the worker stops after
  the primary delete. An obsolete worker cannot write the rows again.
  Native workspaces are external files. Neither edition's export includes
  workspace files or the interpreter's live memory.
- The store retains saved turns, content and search indexes for live
  sessions. The browser reads only the last 32 turns for a new prompt.
  Staged queue changes share committed receipts, as they do in the
  native gateway; they do not copy all prior results on each change.
- The shared event hub limits its in-memory replay. The native disk
  journal rotates at turn start. The browser keeps its existing 2 MiB
  per-session replay window. The physical SQLite sidecar can stay at its
  largest size after it deletes rows. Free pages can serve later writes.
- The main store retains workspace metadata after session deletion, as
  the native store does. The `/metrics` per-session totals are cumulative
  over one boot, like native totals. Neither owner is a private work file
  or live interpreter. A claim of constant total bytes must account for
  those records and for the retained session's durable transcript.


### Browser results

Chrome 157.0.8103.80 ran both workloads in each edition on macOS 27.2.1
(arm64). The browser builds were from `2000ca6b`, before the branch
rebase. The workloads ran in separate browser profiles on the same host.
The saved warm-up turn is not in the load totals.

| Edition and workload | Load (s) | Complete | Cancel | Turn p50 / p95 (ms) |
| --- | --- | --- | --- | --- |
| `vis-micro`, retained | 1,800.1 | 1629 | 543 | 308 / 1478 |
| `vis-micro`, churn | 1,852.6 | 1680 | 560 | 215 / 1160 |
| `vis`, retained | 1,803.2 | 1629 | 543 | 307 / 1515 |
| `vis`, churn | 1,847.5 | 1680 | 560 | 210 / 1160 |

The next tables show start / middle / end and the slope per minute in
parentheses. The slope is a least-squares fit to the last third of the
run, not the difference between two endpoints. Each SQLite page is
8 KiB. All OPFS bytes in this test were in `/.vis-store/.opaque`. The JS
column adds the page, gateway and storage worker samples. Garbage
collection can make this value decrease between samples.

| Edition and workload | OPFS (KiB) | Main DB (pages) | Sidecar DB (pages) |
| --- | --- | --- | --- |
| `vis-micro`, retained | 1,496 / 6,064 / 7,880 (+127.28) | 166 / 412 / 639 (+15.91) | 17 / 342 / 342 (0.00) |
| `vis-micro`, churn | 1,496 / 1,616 / 1,688 (+3.69) | 166 / 176 / 185 (+0.46) | 17 / 22 / 22 (0.00) |
| `vis`, retained | 1,496 / 6,072 / 7,872 (+125.26) | 166 / 413 / 638 (+15.66) | 17 / 342 / 342 (0.00) |
| `vis`, churn | 1,496 / 1,616 / 1,688 (+3.70) | 166 / 176 / 185 (+0.46) | 17 / 22 / 22 (0.00) |

| Edition and workload | Total used JS heap (MiB) | Gateway Wasm (MiB) | Storage Wasm (MiB) |
| --- | --- | --- | --- |
| `vis-micro`, retained | 4.163 / 17.004 / 23.580 (+0.75) | 2.625 / 10.500 / 14.625 (+0.26) | 9.500 / 9.500 / 13.062 (+0.19) |
| `vis-micro`, churn | 4.110 / 8.276 / 4.979 (-0.02) | 2.625 / 2.875 / 3.125 (+0.02) | 9.500 / 9.500 / 9.500 (0.00) |
| `vis`, retained | 4.157 / 18.733 / 16.130 (-1.19) | 2.625 / 10.500 / 14.625 (+0.25) | 9.500 / 9.500 / 13.062 (+0.19) |
| `vis`, churn | 4.286 / 10.473 / 5.012 (-0.03) | 2.625 / 2.875 / 3.125 (+0.02) | 9.500 / 9.500 / 9.500 (0.00) |

| Edition and workload | Saved turn rows | Journal rows | Workspace metadata rows |
| --- | --- | --- | --- |
| `vis-micro`, retained | 1 / 1,137 / 2,173 (+64.24) | 11 / 4,455 / 4,441 (0.00) | 1 / 1 / 1 (0.00) |
| `vis-micro`, churn | 0 / 0 / 0 (0.00) | 0 / 0 / 0 (0.00) | 1 / 281 / 561 (+17.05) |
| `vis`, retained | 1 / 1,137 / 2,173 (+64.03) | 11 / 4,455 / 4,441 (0.00) | 1 / 1 / 1 (0.00) |
| `vis`, churn | 0 / 0 / 0 (0.00) | 0 / 0 / 0 (0.00) | 1 / 281 / 561 (+17.11) |

The retained runs end with 2,173 request search entries and 1,630 reply
search entries per edition. The journal reached 4,462 rows and
2,097,136 bytes. Its page count stopped growing before the middle
sample. The main database kept growing as expected for a saved
transcript. Both storage and gateway Wasm grew, so the retained runs do
not show a memory or storage plateau.

In churn, sampled private files, journal rows and saved turns stayed at
zero after each delete. The sidecar used 22 pages after warm-up, with
five free pages for reuse. The main database added 19 pages as it kept
workspace metadata. No sample kept prompt cache, checkpoint or pending
turn payload bytes. These samples are at cycle boundaries, not peaks
while a turn runs. The package checks separately verify that both idle
and active runtime leases end on session delete.

Each half of a churn run deleted the same number of sessions and ran
the same load. The next table compares allocations at the end of each
half. The storage worker reused its allocation. The gateway added four
64 KiB Wasm pages in the second half, in both editions. This rules out a
plateau for the gateway in this test. The browser keeps native-compatible
per-session usage totals for the life of the boot. CDP measures total
allocated pages; it does not identify which allocation caused growth.

| Edition | Cycles in each half | Samples (s) | Gateway Wasm (bytes) | Storage Wasm (bytes) |
| --- | --- | --- | --- | --- |
| `vis-micro` | 280 | 900.6 / 1,852.6 | 3,014,656 / 3,276,800 | 9,961,472 / 9,961,472 |
| `vis` | 280 | 900.6 / 1,847.5 | 3,014,656 / 3,276,800 | 9,961,472 / 9,961,472 |

Firefox 157.0 and WebKit 27.2 ran a shorter check in both editions, with
a sample every eight turns. The OPFS values use the same units and
slope as above. The churn sidecar again stopped at 22 pages and kept no
deleted file or event rows. These runs do not measure memory.

| Browser | Edition and workload | Load (s) | Turns | OPFS (KiB) |
| --- | --- | --- | --- | --- |
| Firefox | `vis-micro`, retained | 47.9 | 56 | 1,496 / 1,656 / 1,880 (+472.70) |
| Firefox | `vis-micro`, churn | 47.9 | 56 | 1,496 / 1,536 / 1,536 (0.00) |
| Firefox | `vis`, retained | 47.1 | 56 | 1,496 / 1,712 / 1,880 (+458.58) |
| Firefox | `vis`, churn | 50.5 | 56 | 1,496 / 1,536 / 1,536 (0.00) |
| WebKit | `vis-micro`, retained | 47.1 | 60 | 1,496 / 1,712 / 1,904 (+567.34) |
| WebKit | `vis-micro`, churn | 52.1 | 64 | 1,496 / 1,536 / 1,536 (0.00) |
| WebKit | `vis`, retained | 47.0 | 60 | 1,496 / 1,712 / 1,904 (+567.41) |
| WebKit | `vis`, churn | 53.0 | 64 | 1,496 / 1,536 / 1,536 (0.00) |

### Heap census

Build a census package with `VIS_WEB_HEAP_CENSUS=1` and a separate
`VIS_WEB_PACKAGE_OUT`. Serve it with `VIS_WEB_DIR` (or `VIS_WEB_FULL_DIR`)
and run the churn with `VIS_SOAK_HEAP_CENSUS=1 VIS_SOAK_BATCH_CYCLES=280`.
The census counts live gateway allocations by exact size up to 4 KiB.
A census sample does not read `/metrics`. Its per-session reply grows with
the number of deleted sessions and raises the Wasm high-water mark.

Chrome 157.0.8103.80 ran three identical 280-cycle churn batches in each
edition. The build was the page-owned gateway. The rows show the live
heap and Wasm memory after each batch. Both editions gave the same block
changes; full had 35 fewer live bytes.

| Batch | Live bytes (micro) | Change | Live blocks | Wasm memory (micro / full) |
| --- | ---: | ---: | ---: | --- |
| Start | 923,417 | | 14,994 | 2,752,512 / 2,752,512 |
| 1 | 958,393 | +34,976 | +280 | 2,752,512 / 2,752,512 |
| 2 | 993,561 | +35,168 | +280 | 2,818,048 / 2,818,048 |
| 3 | 1,003,641 | +10,080 | +280 | 2,818,048 / 2,818,048 |

Each batch keeps 280 blocks of 36 bytes: one session ID for each deleted
session, held as a key of the per-session usage map. The other change is
that map's table. It moved to a 16 KiB size class in batch 1 and to a
32 KiB class in batch 2. Batch 3 needs no new table and adds only the
keys. Wasm memory grew by one 64 KiB page for the table in batch 2 and
stayed flat in batch 3. The bound is one key and one table slot for each
session that the boot creates. Native keeps the same row: the native test
`usage_keeps_one_row_per_deleted_session` gives 841 rows and 30,276 key
bytes for 841 sessions. The browser `/metrics` reply showed the same two
numbers after the same 840 cycles and warm-up.

Firefox 159.0 and WebKit 27.2 ran the same census on the shared-worker
gateway. They gave the same live byte and block changes as
Chrome: +34,976, +35,168 and +10,080 bytes, with +280 blocks in each batch.
Both micro runs ended at 2,818,048 bytes of Wasm memory and both full runs
at 2,883,584. In each run the memory grew by one page in batch
2 and stayed flat in batch 3.

In Firefox, a Worker Fetch that the Service Worker sees but does not
answer keeps its connection after an abort. After six cancelled turns the
soak had no free HTTP/1.1 connection to the provider, and the next turn
stayed in `streaming`. Where the gateway stops with its page, it now
sends provider requests from the page (`page-fetch.js`), where an abort
closes the connection.
`browser-provider-cancel.mjs` cancels eight turns and then runs one.

The same census on `ff7c906e`, before `049fb7ab`, kept 215,062 bytes and
7,784 blocks in the first batch. The largest classes were 1,960 blocks of
40 bytes (seven per cycle), 1,120 blocks of 32 bytes (one per turn), 790
blocks of 36 bytes and 3,920 blocks of 4 bytes. After `049fb7ab`, which
settles cancelled sleeps and removes the live costs of deleted sessions,
only the 280 usage keys stay. That older build ran the gateway in the
Service Worker. Its second batch stopped with a 503 reply to a session
delete.
