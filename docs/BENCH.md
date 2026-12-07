# Gateway benchmark

Historical loopback baselines for both gateway editions on a shared macOS arm64 host.

## Machine and method

Mac16,6 (M4 Max, 14 cores, 36 GiB), macOS 27.2.1 (26B131), stable Rust 1.100.1. Use a clean checkout and extract the stripped `bin/release` archives into `micro` and `full`. The packer uses the `bin/build` release profile. Full includes inference libraries. The test uses no model packs or live accounts.

```sh
VIS_RELEASE_STD=stable VIS_BUILD_JOBS=2 bin/release \
  --output "$TMPDIR/vis-bench-archives"
tools/e2e/bench.py --micro /path/to/micro --full /path/to/full \
  --output /path/to/bench.json
```

| Measure | Method |
| --- | --- |
| Startup | Fresh `HOME`, `VIS_HOME`, scratch, store, session root, token and loopback port. Time until the first authenticated `/readyz` from the started PID. The scripted provider runs outside its process tree. |
| Turns | 100 sequential turns in separate sessions by type. Run 34 text, 33 eval and 33 held turns. Cancel held turns after provider receipt. Check final state, text reply and `py3` stdout `42`. Measure submission to terminal status, including 5 ms polling and HTTP. |
| Reads | Warm up once, then make 1,000 sequential authenticated `GET /v1/sessions?limit=1` requests. |
| RSS | Sample with `proc_pid_rusage` every 20 ms during turns, including first-session and final samples. Final RSS precedes the read test. Track main and descendant RSS separately. Tree peak is the highest combined sample. Shared pages can count twice and samples can miss short-lived allocations or children. |
| CPU | User plus system time through the last GET. Child CPU counts live and reaped descendants. Provider, client and shutdown are outside the count. |

## Turn performance follow-up

Same workload, plus 30 s idle before session creation. Workload CPU excludes idle. Each row is one run at the listed host load. The first Before Full run timed out starting the session worker. The table shows its retry.

| Label | Build | Runtime |
| --- | --- | --- |
| Before | `df919dc2` | 0.5.57 |
| After | `2ef79c9f` | 0.5.57 |
| G1 | `655763cf` | 0.5.58, smaller session worker |

| Build | Text p50 / p95 (ms) | Tool p50 / p95 (ms) | Cancel p50 / p95 (ms) | Tree CPU (s) | Idle CPU (30 s) | Tree RSS idle / peak / final (MiB) | Executable (bytes) | Load start to end |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| Before micro | 3039 / 6646 | 7132 / 21111 | 2573 / 7304 | 260.06 | 0.019 | 15.0 / 178.3 / 19.4 | 8,083,200 | 58.8 to 81.8 |
| Before full | 3620 / 5703 | 10040 / 14696 | 3409 / 6710 | 269.61 | 0.024 | 23.4 / 184.8 / 26.7 | 9,381,296 | 110.7 to 61.6 |
| G1 micro | 2186 / 4073 | 7098 / 13380 | 2495 / 4163 | 176.86 | 0.021 | 14.8 / 84.1 / 20.1 | 7,933,072 | 83.9 to 52.6 |
| G1 full | 2109 / 4489 | 5503 / 11825 | 2046 / 4269 | 174.97 | 0.022 | 23.3 / 89.3 / 24.8 | 9,247,712 | 52.6 to 108.6 |
| After micro | 708 / 1270 | 1497 / 3060 | 599 / 1366 | 49.00 | 0.018 | 15.2 / 152.0 / 97.1 | 8,083,216 | 59.8 to 100.9 |
| After full | 611 / 1050 | 1502 / 2202 | 597 / 1066 | 48.57 | 0.020 | 23.4 / 155.7 / 105.6 | 9,381,296 | 100.9 to 66.9 |

The Before and G1 builds checked all 225 MiB of the pinned package at admission and again before a new worker opened. Each eval started a worker. macOS `sample` showed runtime file reads and path resolution.

First turns in a separate Before trace. Rows overlap. SQLite includes client polls. A dash means the phase didn't run.

| Phase (ms) | Text | Tool | Cancel |
| --- | ---: | ---: | ---: |
| End to end | 2557 | 6302 | 1815 |
| Queue lock wait | <0.1 | <0.1 | <0.1 |
| Admission | 2505 | 1895 | 1803 |
| Queue transition | 2489 | 1886 | 1797 |
| Package SHA-256 | 2466 | 3465 (two passes) | 1789 |
| Prompt and history | 4.9 | 4.1 | 3.1 |
| Provider request to headers | 3.8 | 2.5 | 1.1 |
| Stream read / SSE parse | 1.4 / <0.1 | 1.9 / 0.1 | 0.8 / <0.1 |
| Journal writes / SQLite step writes | 5.4 / 3.4 | 3.7 / 2.5 | 0.5 / — |
| SQLite work | 17.5 | 237.5 | 8.0 |
| Open worker, including second SHA-256 pass | — | 4261 | — |
| Jail setup | — | 64.9 | — |
| Launch, including socket accept | — | 1457 | — |
| Worker hello | — | 1102 | — |
| Worker eval | — | 18.3 | — |
| Save checkpoint, including sync and rename | — | 64.0 | — |
| Settle | 6.8 | 4.0 | 2.3 |

The tool trace spent 20 ms spawning and 1,431 ms waiting for its socket. Checkpoint sync and rename took 8.5 ms. Runtime verification dominated pre-provider time. Idle CPU and loopback reads also stayed low.

| Change in After build | Behavior and check |
| --- | --- |
| SHA-256 | Reuses the TLS implementation with the same bytes and digest. Review and pin share one pass. Later verification still rereads every byte, including at worker open. A test counts passes and detects changed bytes. |
| Worker reuse | Active workers with saved checkpoints can serve the same session within 30 s, with up to 8 idle workers. File grants, changes in authority, session root, runtime pin or tool binding, or a stale lease block reuse. The relay drops the prior bridge. Tests check one start for three nearby turns, a new start after exit and PID reuse in a release build. Live workers increase final RSS. |

The After builds miss the 68 ms text, 60 ms cancel, 151 ms tool and 11 s CPU goals. Workspace and SDK quick checks passed.

### Native session worker follow-up

`d2bf1bb4` applies the fixes to `4aa1bc01` with the native session worker. Same 100-turn test. SDK quick checks passed four tests per edition.

| Build | Text p50 / p95 (ms) | Tool p50 / p95 (ms) | Cancel p50 / p95 (ms) | Tree CPU (s) | Idle CPU (30 s) | Tree RSS idle / peak / final (MiB) | Executable (bytes) | Load start to end |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| Rebased micro | 385 / 684 | 857 / 1727 | 323 / 889 | 35.93 | 0.014 | 15.2 / 82.6 / 45.4 | 7,949,712 | 43.7 to 75.0 |
| Rebased full | 612 / 1270 | 1360 / 2624 | 576 / 985 | 41.02 | 0.027 | 20.9 / 82.5 / 54.3 | 9,247,856 | 58.4 to 84.4 |

### Package admission follow-up

Same Mac and stripped stable profile with locked runtime 0.5.58 and Full inference libraries. `sample` on `175ced02` found file reads, metadata and path resolution on the blocking lane.

Micro spans cover 8 turns of each kind at host load 65.3–75.5. Each cell is the median of per-turn phase totals. Rows overlap. SQLite and response projection include poll reads. A dash means the phase didn't run.

| Phase (ms) | Text | Tool | Cancel |
| --- | ---: | ---: | ---: |
| End to end | 479.37 | 1191.26 | 499.56 |
| Submission | 444.96 | 498.37 | 495.16 |
| Queue admission | 443.90 | 493.66 | 471.89 |
| Pin admission | 434.91 | 489.37 | 466.08 |
| Full package SHA-256 | 434.55 | 1020.53 (two passes) | 463.77 |
| Open or attach worker, including second SHA-256 | — | 604.97 | — |
| Prompt build | 4.44 | 3.99 | 5.40 |
| Provider request to headers | 1.10 | 3.31 | 0.71 |
| Journal writes | 2.17 | 5.07 | 0.90 |
| Journal sync per event | — | — | — |
| SQLite commits | 0.97 | 1.24 | 0.60 |
| Response projection | 3.70 | 68.41 | 0.98 |

| Area | Behavior |
| --- | --- |
| Store | Journal appends in event order without per-event sync. SQLite WAL uses `NORMAL`. Each iteration commits forms, attachment references and its recovery checkpoint before turn completion. Terminal status is a separate write. |
| Package verification | On supported local filesystems, the cache checks each path, device, inode, mode, size, nanosecond mtime and ctime, plus the full manifest digest and review marker. A verified digest is cached only if pre- and post-hash checks agree. |
| Full hash | The first admission, install, cold worker start, metadata or scan order change, unsupported filesystem, or ctime less than 1 s old hashes all files (140 MiB in this run). |
| Integrity checks | A unit test changes one byte and restores mtime. Verification rejects it. A release test gets HTTP 409 in both editions after changing an installed byte after two successful text turns. |
| Worker check | First text turn leaves no worker. Two tool turns separated by a text turn reuse a PID. After expiry the PID changes. The test uses 5 s idle and a 200 ms sweep. |
| Samples | The Micro cache check still scans about 1,900 files. Samples show 509 stacks at `lstat`, 497 at `getattrlist`, 185 at directory reads and 203 at `read`. A separate Full sample shows 601 at `read`. |

[Turn defaults and integrity rules](TURN-JOIN.md).

#### Timed releases

`tools/e2e/bench.py` ran 100 turns, 1,000 reads and 30 s idle sampling per row. Tree CPU covers the timed workload. The first Micro build has disabled spans. Its uninstrumented baseline is 7,949,712 bytes. The cache and TTL row precedes the startup changes.

| Build | Text p50 / p95 (ms) | Tool p50 / p95 (ms) | Cancel p50 / p95 (ms) | Tree CPU (s) | Executable (bytes) | One-minute load, start to end |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Before micro `175ced02` | 782.1 / 1097.3 | 1815.6 / 2805.1 | 825.4 / 1185.9 | 42.11 | 7,949,744 | 77.6 to 132.2 |
| Before full `175ced02` | 406.3 / 939.0 | 958.0 / 2322.3 | 459.2 / 909.9 | 39.14 | 9,247,856 | 72.0 to 100.3 |
| Cache and TTL micro `bf1e93cd` | 110.8 / 342.9 | 299.8 / 624.7 | 81.4 / 218.9 | 8.25 | 7,949,808 | 76.2 to 94.3 |
| Size-fixed micro `b4019887` | 63.1 / 168.5 | 166.5 / 332.0 | 46.5 / 119.9 | 7.60 | 7,966,576 | 76.2 to 70.8 |
| Size-fixed micro, lower load `b4019887` | 37.7 / 169.9 | 110.5 / 430.5 | 39.1 / 126.5 | 7.46 | 7,966,576 | 44.8 to 56.5 |
| After full `68339fef` | 44.3 / 150.3 | 126.8 / 352.8 | 35.6 / 125.4 | 7.68 | 9,281,328 | 164.7 to 142.4 |
| After full, lower load `68339fef` | 185.8 / 587.5 | 511.4 / 1018.2 | 178.8 / 374.4 | 8.84 | 9,281,328 | 91.5 to 85.7 |
| Size-fixed full `b4019887` | 37.1 / 90.8 | 81.2 / 388.9 | 30.2 / 97.7 | 7.28 | 9,281,248 | 78.7 to 64.6 |

Gaps below are measured p50 or CPU minus the target.

| Metric | Target | Size-fixed micro gap | Lower-load micro gap | Size-fixed full gap |
| --- | ---: | ---: | ---: | ---: |
| Text p50 (ms) | 68 | -4.9 | -30.3 | -30.9 |
| Tool p50 (ms) | 151 | +15.5 | -40.5 | -69.8 |
| Cancel p50 (ms) | 60 | -13.5 | -20.9 | -29.8 |
| Tree CPU (s) | 11 | -3.4 | -3.5 | -3.7 |

The size-fixed builds add 16,864 Micro bytes and 33,392 Full bytes over the uninstrumented baselines. They add the package cache and startup checks. The shared deadline uses one conversion. The lower-load Full retry at `68339fef` had slower wall times. Host load varied between runs.

#### Cold session start under load

The worker initializes its language engine during hello and sends stdout before the eval reply on the same connection. Hello now has 10 s from socket accept after spawn, while ordinary requests have 5 s. On startup timeout, the block carries a deadline error, `is_timeout: true`, and no stdout.

| Full build | Cold-start result on `read-populated-media` |
| --- | --- |
| `175ced02` | 37 matching runs, then 32 of 35 exchanges matched at load 131.4. The block showed `silent: true` and two transcript reads lacked `42`. The gateway logged a startup deadline before first eval, with no warm worker or startup-step detail. |
| First build with fix | 35/35 exchanges in each of 24 runs, load 128.1–193.5. |
| `b4019887` | 35/35 exchanges in each of 24 runs, load 52.9–65.7. |

`VIS_BUILD_JOBS=2 bin/check` passed on macOS arm64 with the runtime and manual staged. Windows cross checks lacked the x64 compiler and arm64 target. Linux arm64 Clippy passed for `vis-guest-native`, including test targets.
