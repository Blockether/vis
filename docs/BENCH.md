# Gateway benchmark

These are loopback measurements of the two macOS arm64 editions. They are
historical baselines, not results for the current release candidate. The
host also ran other development jobs. Do not treat these latency results as
limits or use them to predict production load.

## Machine and method

- Machine: Mac16,6, Apple M4 Max, 14 CPU cores, 36 GiB memory, macOS 27.2.1
  (26B131).
- Builds: stable Rust 1.100.1 and the stripped release profile from
  `bin/build` via `bin/release`. The full edition includes the inference
  libraries. No model pack is installed or loaded.

Build the archives from a clean checkout, extract them into `micro` and
`full`, and run:

```sh
VIS_RELEASE_STD=stable VIS_BUILD_JOBS=2 bin/release \
  --output "$TMPDIR/vis-bench-archives"
tools/e2e/bench.py --micro /path/to/micro --full /path/to/full \
  --output /path/to/bench.json
```

Each start has a fresh `HOME`, `VIS_HOME`, runtime scratch, store,
workspace, token and loopback port. The scripted provider runs outside the
process tree. There is no live account. Startup time ends at the first
authenticated `/readyz` response from the started PID.

Each measurement runs 100 sequential turns: 34 text turns, 33 eval tool
turns and 33 held turns that the client cancels after the provider receives
them. Each kind has its own session. The script checks each final state and
text reply, and checks `py3` stdout `42` in each tool trace. Turn latency
starts at submission and ends when the client reads the terminal status.
The client polls every 5 ms, so the results include poll and HTTP overhead.
After the turns, one warm-up request precedes 1,000 sequential authenticated
`GET /v1/sessions?limit=1` requests.

RSS comes from macOS `proc_pid_rusage`. Peak is the largest sample during
the turns at 20 ms intervals, including the first-session and final samples.
Final RSS is after the last turn and before the GET test. Process RSS and the
sum for live descendants are separate. The tree peak is the highest sum in
one sample. It is not the sum of the two separate peaks. Shared pages can
appear in more than one process. Samples can miss brief allocations. User
plus system CPU time runs through the final GET, not shutdown. Child CPU
includes live workers and reaped descendants. The sampler ignores children
that exit before it can read their RSS. The CPU times exclude the provider
and the measurement client.


## Turn performance follow-up

This run uses the same Mac, loopback provider, 100 turns and 1,000 reads as
above. Each row is one run. It includes a 30-second idle check before
session creation. The idle CPU does not count in the workload CPU. The host
also ran other jobs. Do not compare these wall times as if the host load
were the same.

The builds use stable Rust and the stripped release profile from
`bin/build`. The before build is `df919dc2`. The after build is `2ef79c9f`.
Both use runtime package 0.5.57. The separate G1 build is `655763cf`. It
uses runtime package 0.5.58 and a smaller session worker. The full builds have the inference libraries. No model pack or
live model account is used. The first before run of `vis` stopped when
the session worker did not start in time. The table shows its complete retry.

| Build | Text p50 / p95 (ms) | Tool p50 / p95 (ms) | Cancel p50 / p95 (ms) | Tree CPU (s) | Idle CPU (30 s) | Tree RSS idle / peak / final (MiB) | Executable (bytes) | Load start to end |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| Before micro | 3039 / 6646 | 7132 / 21111 | 2573 / 7304 | 260.06 | 0.019 | 15.0 / 178.3 / 19.4 | 8,083,200 | 58.8 to 81.8 |
| Before full | 3620 / 5703 | 10040 / 14696 | 3409 / 6710 | 269.61 | 0.024 | 23.4 / 184.8 / 26.7 | 9,381,296 | 110.7 to 61.6 |
| G1 micro | 2186 / 4073 | 7098 / 13380 | 2495 / 4163 | 176.86 | 0.021 | 14.8 / 84.1 / 20.1 | 7,933,072 | 83.9 to 52.6 |
| G1 full | 2109 / 4489 | 5503 / 11825 | 2046 / 4269 | 174.97 | 0.022 | 23.3 / 89.3 / 24.8 | 9,247,712 | 52.6 to 108.6 |
| After micro | 708 / 1270 | 1497 / 3060 | 599 / 1366 | 49.00 | 0.018 | 15.2 / 152.0 / 97.1 | 8,083,216 | 59.8 to 100.9 |
| After full | 611 / 1050 | 1502 / 2202 | 597 / 1066 | 48.57 | 0.020 | 23.4 / 155.7 / 105.6 | 9,381,296 | 100.9 to 66.9 |

Each turn with a pinned runtime checked the whole package before the
provider request. The legacy package has about 225 MiB of files. Starting a
new worker also checked the pin before opening the worker. Before the fix,
ordinary eval turns did not keep saved workers for the next turn. G1 made
the worker smaller, but still did both checks and started a worker for each
ordinary eval turn. The `sample` captures on macOS show file reads and path
resolution on the runtime check thread. The idle CPU and loopback read
latencies do not show a busy idle loop or a loopback delay that explains
the turn times.

The table below gives wall times from the first text, tool and cancel
turns in a separate trace of the before build. The trace spans include
nested calls. Do not add the rows. The store row also includes reads from
the polling client. A dash means that the phase did not run.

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

The tool trace spent 20 ms in process spawn and 1431 ms waiting for
its socket. Checkpoint sync and rename took 8.5 ms. The journal appends
records without a sync for each event. Neither a fixed wait nor the SQLite work in this trace accounts for
the seconds before the provider request.

The gateway now uses the SHA-256 implementation it already links for TLS.
The bytes, digest and package checks are the same. The initial review and
pin use one pass instead of two. Later pin checks still read all the
bytes, including the check before a worker opens. The count test checks
that review and pin read once and that verification detects changes.

An ordinary worker with a saved checkpoint can run the next turn in
the same session if it starts within 30 seconds. The existing limit of
eight idle workers still applies. The worker must be active. A file grant, a different authority,
workspace, runtime pin or tool binding, or a stale lease prevents reuse.
The relay does not keep the previous turn's bridge. A count test checks
one start for three nearby turns and a new start after process exit. The
release profile also saw the same worker PID on the next eval turn. The
live worker explains the higher final RSS. Cold idle RSS is almost the
same.

The fixes reduce CPU and turn latency, but do not reach the 68 ms text,
60 ms cancel, 151 ms tool or 11 s CPU targets. The full package check is
still on each admission path. A faster integrity check needs a design that
still detects changed package bytes. Repeat the timed test on a quiet host
and on the merge that includes G1.

The workspace checks and the SDK quick suite passed. The native golden
replays still need the staged manual. The micro gate matched 737 exchanges,
found two differences for `GET /docs`, and could not run six manual
exchanges. The same two `GET /docs` differences occur on the before build.
The full replay matched 87 exchanges, found the same two differences, and
could not run 13 exchanges that need model packs. The pinned display pack
was not available from its repository, so the manual could not be
prepared. The browser checks that come after replay did not run.

### G1 rebase

Build `d2bf1bb4` applies the same fixes on `4aa1bc01`, with the native
session worker. The same 100-turn test gives:

| Build | Text p50 / p95 (ms) | Tool p50 / p95 (ms) | Cancel p50 / p95 (ms) | Tree CPU (s) | Idle CPU (30 s) | Tree RSS idle / peak / final (MiB) | Executable (bytes) | Load start to end |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| Rebased micro | 385 / 684 | 857 / 1727 | 323 / 889 | 35.93 | 0.014 | 15.2 / 82.6 / 45.4 | 7,949,712 | 43.7 to 75.0 |
| Rebased full | 612 / 1270 | 1360 / 2624 | 576 / 985 | 41.02 | 0.027 | 20.9 / 82.5 / 54.3 | 9,247,856 | 58.4 to 84.4 |

The builds still miss the turn and CPU targets. The load differs
between runs.

The copied manual and locked runtime packages resolved the missing inputs.
Micro golden replay matched 745 exchanges with no skips. Full replay
matched 89 exchanges and skipped 13 that need model packs. There were no
differences. The SDK quick suite passed four tests per edition.
`bin/check` also passed the Chromium tests. Browser inference that needs
separate models and a WAV fixture was not staged.

### Package admission follow-up

This test uses the same Mac, the locked native session worker (0.5.58),
Both editions use stable Rust and the stripped
release profile. The full edition loads the inference libraries. It does
not load model packs. The provider is a loopback fixture. The test does
not call a live provider.

First, `sample` showed file reads, metadata calls and path resolution on
the blocking lane in the release build at `175ced02`. Temporary wall-time
spans in micro measured eight turns of each kind with a one-minute host load of
65.3 to 75.5. The 479 ms text median below and the earlier 385 ms text
median come from separate runs. Use the spans to locate work, not to
compare those two medians. Each cell is the median across turns of the
sum for that phase. Rows overlap. The SQLite and response rows include
poll reads. A dash means that the phase did not run.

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

The journal appends in event order, with no file sync for each event.
The store uses SQLite WAL with `NORMAL` sync. Each iteration writes the forms, attachment references and
replay checkpoint in one transaction. Terminal status is a separate
write. Iterations are written before turn completion.
Moving all writes to the end would change progress reads and recovery.
The profile did not show a journal or commit cost that justified it.

The native host now checks each file and directory on supported local
filesystems instead of reading all 140 MiB of the session package on a hit.
The fingerprint has the path, device, inode, mode, size, nanosecond
modification and change times, and the full manifest digest. The cache
stores a verified digest only when the checks before and after hashing
agree. The first admission for a package, an install and a cold worker
start still hash all files. A metadata change, an unsupported
filesystem or a change time less than one second old requires the
full path. The review marker
is checked on hits. A unit test restores the original modification time
after changing one byte and still gets a refusal. A public release test
changes an installed byte after two successful text turns and gets HTTP
409 in both editions. A real worker check finds no worker after the first
text turn, the same PID on two tool turns with a text turn between them,
and a new PID after expiry. This test sets the idle limit to five seconds
and the sweep interval to 200 ms. See [TURN-JOIN.md](TURN-JOIN.md) for
the defaults and integrity rules.

A second `sample` of micro, with the cache enabled, shows 509 stacks at
`lstat`, 497 at `getattrlist` and 185 at directory reads. It shows 203 at
`read`. The earlier full sample shows 601 at `read`. These separate
samples locate work; they do not measure a speed ratio. The cache must
still check metadata for each installed entry, about 1,900 files for
this runtime release.
The tool turn also opens or reuses the worker and saves the iteration
checkpoint. These costs remain in the latency; the load and the 5 ms
client polling interval also affect the result.

#### Timed releases

Each row uses `tools/e2e/bench.py` with 100 turns, 1,000 reads and 30
seconds of idle sampling. The CPU column covers the gateway and its
children during the timed work. The first micro build has temporary
spans built in but disabled during the test. Its uninstrumented baseline
is 7,949,712 bytes in the G1 table. The cache and TTL row is from before
the startup changes. The load differs between runs, so these rows do not
rank the two editions.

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

The table gives measured p50 or CPU minus the target. Negative values
meet the target in that run; positive values show the remaining gap.

| Metric | Target | Size-fixed micro gap | Lower-load micro gap | Size-fixed full gap |
| --- | ---: | ---: | ---: | ---: |
| Text p50 (ms) | 68 | -4.9 | -30.3 | -30.9 |
| Tool p50 (ms) | 151 | +15.5 | -40.5 | -69.8 |
| Cancel p50 (ms) | 60 | -13.5 | -20.9 | -29.8 |
| Tree CPU (s) | 11 | -3.4 | -3.5 | -3.7 |

CPU is below the target in each after run. The lower-load micro repeat
and the size-fixed full run meet all p50 targets. The other size-fixed
micro run still needs 15.5 ms to reach the tool target.
The earlier full release has slower wall-time medians in its lower-load
repeat. A one-minute load average is not a control for scheduling and
I/O in a particular turn. The wall-time targets do not hold across runs.

The size-fixed executables add 16,864 bytes to the uninstrumented micro
baseline and 33,392 bytes to full. Both builds stay within the release
limits. The changes add the package cache and the startup checks. The
released binaries use the shared deadline without a second conversion,
and the cache checks every entry in scan order. A changed order causes
a full re-hash. No size limit changed.

#### Cold session start under load

The full release at `175ced02` matched 37 runs of `read-populated-media`
then matched 32 of 35 exchanges at a one-minute load of 131.4. The block
had `silent: true` and two transcript reads lacked the result `42`.
The gateway logged a worker startup deadline before the first eval.
There was no warm worker in the session. The old log did not name the
startup step. The worker initializes the language engine during hello.
It sends stdout before the eval reply on the same connection.

The startup deadline is ten seconds between socket accept and hello after
spawn. Hello had used the five seconds for an ordinary request.
The pump now uses the shared startup deadline for session hello. The
ordinary request limit is unchanged. If startup still times out, the
block has a deadline error and `is_timeout: true`, with no stdout.
The first full release with the fix matched all 35 exchanges in 24 runs
at one-minute loads from 128.1 to 193.5. The size-fixed full release
matched the same 35 exchanges in 24 runs at loads from 52.9 to 65.7.
No golden fixtures changed.

`VIS_BUILD_JOBS=2 bin/check` passed on macOS arm64 with the runtime
and manual staged. Required native replay matched 745 micro and 89 full
exchanges. Thirteen full exchanges needed unstaged model packs. Chromium
matched 440 exchanges in 44 sets. The browser boot was 399,694 bytes
gzip, below the 400,165-byte limit. The browser inference test skipped
the unstaged models and WAV. The Windows cross checks lacked the x64
compiler and the arm64 target. Linux arm64 Clippy passed for
`vis-guest-native`, including its test targets.
