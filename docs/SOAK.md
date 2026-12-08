# Gateway soak test

The soak runs two gateway boots under mixed loopback load in a fresh test home.

## Run the test

Use a verified archive with the host's stock session and extension runtime. [Release archives](RELEASE.md).

```sh
uv run --no-project tools/e2e/test_soak.py
tools/e2e/soak.py /path/to/vis-micro.tar.gz --quick \
  --output target/soak/quick.json
```

The quick check takes about a minute and runs separately from `bin/check`. Keep the JSON report for partial results on failure.

| Input | Settings |
| --- | --- |
| Load | Omit `--quick` for 30 minutes on `vis-micro` or 15 on `vis`, plus setup, idle checks and restart. Override with `--seconds` and `--clients`. |
| Local build | Build each edition separately with `VIS_BUILD_JOBS=2 bin/build --release`. Add `-p vis-gateway --bin vis-micro --no-default-features` or `-p vis-gateway --bin vis --features full`. |
| Local paths | Set `--binary`, `--edition`, `--resources` and `--runtimes` as needed. Defaults use `target/release`, `target/soak/resources` and `target/soak/runtimes`. Use `--commit` with the full commit for builds outside HEAD. |
| Staged files | Use pinned jail files and packages. Copy prepared runtime inputs from `bin/test-env stage` and the SDK suite if available. Put Full libraries in `resources/inference`. |

## Method

| Check | What runs |
| --- | --- |
| Isolation | Copy packages and create fresh `HOME`, `VIS_HOME`, scratch, store, workspaces, token and loopback ports under `$TMPDIR`. The client hosts a separate HTTP provider. |
| Mixed load | Every 4 s, three clients each create a session and run a text turn, a cancelled turn after the first provider frame, and a jailed eval whose trace must show `42`. Each client forks the completed text turn and deletes the child. |
| Streams | Two subscribers join before each cycle. One reads live. The other waits for all three turns. Both read through a title update, then disconnect. Both streams and replay must give exactly one correct terminal event per turn. |
| Cleanup | Delete sessions. All their workers, native checkpoint files and scratch directories must be gone after the batch. |
| Idle worker | Each boot starts a jailed project extension worker. A separate session runs a tool, waits for its worker to exit after 6 s idle (250 ms reaper interval), then runs the tool on a fresh worker. Deleting the session stops the new worker. Scratch must go on idle exit or delete. The extension may stay until shutdown. |
| Restart | Halfway through, drain a turn waiting for input. Stop the gateway, reopen the same store, answer the new request and check its saved trace and completion. Both shutdowns must leave a checkpointed database with no workers or session scratch. |
| Samples | Every 10 s and at load boundaries, record gateway and tree RSS, gateway file descriptors and threads, live descendants, session scratch count, SQLite and WAL files, journal bytes and `/metrics` aggregates. The sampler leaves the WAL alone. A header generation change or live truncation shows reuse. A WAL of 1,000 pages or more without reuse fails. |
| Slope | Take the median of pairwise slopes over the last two thirds of each boot. Fail when the medians of three time groups rise materially and the fit agrees. Limits are the larger of 4 MiB or 5% for gateway RSS, 8 MiB or 8% for tree RSS, 3 descriptors and 2 threads. Quick runs can have too few samples. HTTP errors, missing or duplicate terminal events and surviving workers also fail. |

## Results

Mac16,6 (arm64, 14 cores, 36 GiB), macOS 27.2.1 (26B131), stable Rust 1.100.1, stripped builds, `VIS_BUILD_JOBS=2`. Compared `6510d016` with `eadf5e86`. Both used locked runtime 0.5.58 and the pinned jail. Full staged inference libraries.

| Executable | Before (bytes) | After (bytes) | Change (bytes) |
| --- | ---: | ---: | ---: |
| `vis-micro` | 8,116,432 | 8,116,448 | +16 |
| `vis` | 9,397,984 | 9,397,984 | 0 |

| Quick check | Result | Micro / Full time | Micro / Full bytes |
| --- | --- | --- | --- |
| `6510d016` | Both passed 54 mixed turns with three clients and one parked-turn restart. Too short for slopes. | 56.2 / 55.4 s | 8,116,448 / 9,397,984 |
| `4fb77af0` with layout and fork changes from `595a46dc` | Two-job `bin/check` passed. Both quick checks passed 54 turns and checked fork checkpoint history cleanup. | 57.9 / 61.1 s | 8,149,856 / 9,448,000 |

Long-run totals and latencies cover mixed turns. Load is the host's one-minute average.

| Edition | Load time | Total elapsed | Turns | Host load start / peak / end |
| --- | ---: | ---: | ---: | ---: |
| `vis-micro` | 30 min | 1,860.0 s | 3,843 | 27.60 / 108.73 / 18.13 |
| `vis` | 15 min | 941.6 s | 2,034 | 18.13 / 38.88 / 26.34 |

| Edition | Turns of each type | Text p50 / p95 (ms) | Tool p50 / p95 (ms) | Cancel p50 / p95 (ms) |
| --- | ---: | ---: | ---: | ---: |
| `vis-micro` | 1,281 | 50.6 / 241.0 | 1,534.3 / 4,279.0 | 34.4 / 171.3 |
| `vis` | 678 | 48.3 / 139.2 | 1,745.5 / 2,663.3 | 34.3 / 81.3 |

The samples are first / last / peak per boot. One project extension worker stayed at the load boundaries. Up to three session workers ran at once.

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

Both editions passed the slopes, reused the WAL on both boots and removed WAL, shared-memory, workers and scratch at shutdown. Usage map entries at the two boot ends were 667 / 617 (Micro) and 340 / 341 (Full).

### Linux arm64 mixed soak

| Run | Result |
| --- | --- |
| 15-minute attempt, existing Podman image, locked package and jail, non-root, no external network, 51 GiB free | Startup passed. The confined tool failed to mount `/proc` before mixed load. System bubblewrap reproduced it with the same jail and container policy. |
| `734ec383`, verified Micro `0.0.2-linux-check` archive, rootless Ubuntu 22.04, stock jail | Passed 600 s of load. Three clients, two boots, 249 text, 249 tool and 249 cancelled turns. Setup and restart included, 654.078 s total. |

| Operation | p50 (ms) | p95 (ms) |
| --- | ---: | ---: |
| Text | 887 | 1,600 |
| Tool | 2,892 | 3,780 |
| Cancel | 1,247 | 1,632 |

Both boots reused the WAL, removed WAL and shared-memory files, passed idle cleanup and restored and answered one parked turn. Gateway RSS slopes were +1.03 and +0.96 MiB/min. Descriptor and thread slopes were zero. Both scoped workers stopped in the separate released worker test. [Podman setup](receipts/linux-podman.md).

### Linux x64 mixed soak

`cdfd2662` used the verified x64 Micro `0.0.2-linux-check` archive and stock jail on the shared VM under Rosetta. Both attempts used three clients and a 600-second load.

| Attempt | Result |
| --- | --- |
| First | Stopped on boot one at 76.318 s after five turns of each type. Loopback GET for turn status raised `BrokenPipeError` with unknown cause. Restart, parked turn and slopes were untested. The separate worker-lifetime test passed. |
| Repeat | Passed 87 turns of each type in 703.653 s with setup and restart. Both boots reused the WAL, removed WAL and shared-memory files and passed cleanup. Restart restored one parked turn. RSS slopes were -0.43 and +0.30 MiB/min, descriptor slopes zero and -0.55/min, thread slopes zero. |

| Operation | p50 (ms) | p95 (ms) |
| --- | ---: | ---: |
| Text | 2,821 | 4,559 |
| Tool | 7,718 | 9,437 |
| Cancel | 4,218 | 4,943 |

## Failures found by the test

| Failure | Fix or result |
| --- | --- |
| Mac process limit blocked the scanner. Cleanup tried it again and left the gateway and one extension worker alive. | Both processes were stopped. `04d8ce6c` tests the failure and signals the gateway before starting the scanner. A separate tool spawn hit the same limit and stopped the run without retries or a longer timeout. |
| Session `DELETE` left native checkpoints and fork checkpoint history. The quick check reproduced it with a stock worker. | `840ccf87` makes the store writer delete both formats and control publication. The regression checks that release keeps checkpoints and a late capture can't restore a deleted one. |
| Idle worker scratch stayed after exit. About 3.7 MiB per directory, mostly bytecode, grew to 1.1 GiB after about 300 cycles. | `1af04212` shares scratch ownership between the launcher and tool dispatcher. The last owner removes it, including on setup failure. |
| Broken pipe stopped a trial without retry. | `340aeec0` records the stack. `df6c47f3` records extension installer errors. |
| Micro boot two failed thread slope with medians of 13, 14 and 16 after warm-up. Periodic scans kept blocking threads alive. A focused check reused the same thread after 3 s idle. | `1f7dc553` sets a 1 s idle lifetime. |

## Limits

The test uses loopback with no inference models or provider accounts. It covers a planned restart, lagging SSE reader and forks before the first runtime checkpoint. It leaves out crashes, host or network failures, concurrent production workloads, saturated TCP buffers and worker state restore on fork. RSS samples can miss peaks and count shared pages twice.

`/metrics` retains one usage summary per session, including deleted sessions, until shutdown. The report stores `per_session_count` without IDs. The slope check leaves this count uncapped. Cancelled turns count toward `turns_failed`, which is separate from the cancellation assertion.
