# Size

`vis-micro` is the gateway without local inference, decision models, speech recognition and speech synthesis.
It has no size limit (user decision of 2026-12-06). `bin/check` and
`bin/release` report its size.

- Each slice reports `vis-micro` before and after.
- A dependency needs a row in `docs/deps/<crate>.md` with its measured cost.
- Full `regex`, a YAML library or an embedded catalog does not go into
  `vis-micro` without numbers. Fixed internal patterns use hand-written matchers.
- A budget in `SIZES` goes up only with a row in the ledger below.

## Ledger

Stripped release builds on macOS arm64.

| Date | Commit | `vis-micro` | Note |
| --- | --- | ---: | --- |
| 2026-12-04 | `3b06eef` | 2,443,856 | spine, store, health and M1 routes |
| 2026-12-04 | `01fedbc` | 2,528,048 | events |
| 2026-12-04 | `b1d57e3` | 2,746,896 | command line, tools join |
| 2026-12-04 | `4533871` | 3,396,880 | providers, M1 routes, turn join |
| 2026-12-04 | `35a597d` | 3,830,768 | inference routes, Views and Apps (about 112,000 gzip), Linux jail, configuration and settings; the size slice of wave 6 cuts this |
| 2026-12-04 | `d10880c` | 6,808,336 | full route join with native schema, SQLite and store worker cuts; stable Rust |
| 2026-12-05 | `296c3824` | 7,626,016 | base for the Extensions and MCP changes |
| 2026-12-05 | `244db5f` | 7,642,752 | reviewed package releases, attachment type hints, stateless stdio and tasks, and scoped MCP sign-in |

For these Extensions and MCP changes, the full executable increased from
8,772,880 to 8,789,616 bytes. Both executables increased by 16,736 bytes.
No new dependency or budget change.

### Gateway edition and replay

Stable, stripped macOS arm64 builds use Rust 1.100.1 (`20ddd0171`). Sizes
are bytes.

| Artifact | Base `ab3dba80` | With gateway changes | Change |
| --- | ---: | ---: | ---: |
| `vis-micro` | 7,595,344 | 7,645,136 | +49,792 |
| `vis` without sidecars | 8,892,304 | 8,925,760 | +33,456 |

The last measurements use the same worktree and the published `regex-syntax`
package. The `ecd4a1e3` base already has the shared ATIF decoder and restore
plan. The remaining changes add the commands, turn accounting and
provider fleet updates. The full edition also uses its existing Tokio
dependency to write checked decision uploads.

| Artifact | Base `ecd4a1e3` | With remaining gateway changes | Change |
| --- | ---: | ---: | ---: |
| `vis-micro` | 7,826,544 | 7,843,200 | +16,656 |
| `vis` without sidecars | 9,123,552 | 9,123,840 | +288 |

On the SDK2 base, both sides use the same worktree and stable toolchain.

| Artifact | Base `7ccdb6d4` | With remaining gateway changes | Change |
| --- | ---: | ---: | ---: |
| `vis-micro` | 7,909,856 | 7,926,512 | +16,656 |
| `vis` without sidecars | 9,190,304 | 9,207,120 | +16,816 |

The size limits do not change in this slice. These are stable
measurements, not small-std measurements.

### Provider replay and routing

Stripped macOS arm64 builds use stable Rust 1.100.1. The builds use the same release
version and build ID. The sizes are in bytes.

| Artifact | Base `5627aacb` | With provider changes | Change |
| --- | ---: | ---: | ---: |
| `vis-micro` | 8,109,968 | 8,126,512 | +16,544 |

The native binary adds the OAuth error, routing records and usage estimate.
The existing tokenizer vocabulary stays in a separate file. This change adds
no dependency and does not change a size limit.

### Stop during startup

The macOS arm64 measurements use small std and compare `7ccdb6d4` with
`3f5082b7`.

| Artifact | Base | Slice | Change |
| --- | ---: | ---: | ---: |
| `vis-micro`, bytes | 7,178,624 | 7,178,624 | 0 |

The shared dispatcher change admits the
same authenticated stop request while the host starts. Both host measurements exceed the unchanged
7,112,144-byte small-std cap by 66,480 bytes. No dependency or limit changed.

### Native replay and semantic fold

Stable, stripped macOS arm64 builds use Rust 1.100.1 (`20ddd0171`).

| Artifact | Base `d01232b5` | With the replay changes | Change |
| --- | ---: | ---: | ---: |
| `vis-micro` | 7,562,112 | 7,595,504 | +33,392 |
| `vis` | 8,842,560 | 8,892,464 | +49,904 |

The native code binds the guest fold service, saves the fold in the store,
and uses it for the provider input without changing the saved transcript.
It also reports live replay counts and refuses to discard saved guest
state. The checkpoint refusal adds 48 bytes to each stable executable on
this build. The HTTP replay, TUI and store-sharing tests do not ship in either
product. No new dependency or budget change.

After the rebase on `4f4b3997`, the stable executables measure 7,595,344
and 8,892,288 bytes. Those builds also
include the provider, extension and size changes from main. The table above
measures the replay changes without those changes.

### Runtime input bridge

Stripped macOS arm64 builds use `VIS_VERSION=0.0.1`. Sizes are in bytes.

| Artifact | Base `120755ff` | With the input bridge | Change |
| --- | ---: | ---: | ---: |
| Stable `vis-micro` | 7,528,848 | 7,528,864 | +16 |
| Stable `vis` | 8,825,728 | 8,825,744 | +16 |
| Small `vis-micro` | 6,847,440 | 6,847,456 | +16 |
| Small `vis` | 8,061,568 | 8,061,584 | +16 |

The native bridge admits package input and parks a worker that supports it.
On the later base `c51d00ca`, stable `vis-micro` goes from 7,562,016 to
7,562,032 bytes and small `vis-micro` goes from 6,864,064 to 6,864,080.
The bridge adds 16 bytes on both bases. The later small base already
exceeds the old 6,613,351-byte limit by 250,713 bytes. Set the macOS arm64
small limit to the measured 6,864,080 bytes. The small `vis` in the same
release is 8,078,192 bytes. The stable limits do not change.
No new dependency.

### Native MCP listeners

Small standard library build on macOS arm64 (`aarch64-apple-darwin`).

| Build | `vis-micro` file | `__TEXT,__text` |
| --- | ---: | ---: |
| Base `c51d00ca` | 6,864,064 | 5,306,512 |
| MCP listeners `614daf2` | 6,864,160 | 5,313,488 |
| Local install receipts and errors `51b3282` | 6,864,160 | 5,313,424 |
| Total change | +96 | +6,912 |

The native listeners add a single reader per connection to answer unsolicited
input and release it on close.
After rebase on `d01232b5`:

| Build | `vis-micro` file | `__TEXT,__text` |
| --- | ---: | ---: |
| Base `d01232b5` | 6,864,096 | 5,308,676 |
| Extension and MCP changes | 6,864,176 | 5,315,584 |
| Change | +80 | +6,908 |

The small standard library limit is 6,864,080 bytes. The base is 16 bytes
above it. The build with these changes is 96 bytes above it. This slice does
not reduce text by 40 KB or change a budget. The stable builds are 7,562,224
bytes for `vis-micro` and 8,859,184 bytes for `vis`.

### Owned SDK sessions

Stripped stable releases on macOS arm64, in bytes.

| Artifact | Base `d01232b5` | With SDK startup fix | Change |
| --- | ---: | ---: | ---: |
| `vis-micro` | 7,562,112 | 7,562,128 | +16 |
| `vis` | 8,842,560 | 8,842,576 | +16 |

The native owned-stdio host admits anonymous loopback providers from its
working directory when it has no machine provider. It reuses the provider
config parser. No new dependency or budget change.

After rebase on `4f4b3997`, the same build and measure steps give:

| Artifact | Base `4f4b3997` | With SDK startup fix | Change |
| --- | ---: | ---: | ---: |
| `vis-micro` | 7,561,984 | 7,562,000 | +16 |
| `vis` | 8,842,416 | 8,842,432 | +16 |

### Extension Center and MCP supervision

Stable, stripped builds on macOS arm64. Measurements use the same Rust
tools on `da79b850` and `dd70fd8c`.

| Artifact | Base | With this slice | Change |
| --- | ---: | ---: | ---: |
| Host `vis-micro` | 7,759,376 | 7,875,760 | +116,384 |
| Host `vis` | 9,056,304 | 9,139,744 | +83,440 |

The native executable includes archive verification, package sync and legacy
migration, scoped settings and uploads, and MCP supervision. The HTTP and
stdio transports share the task and input code. No new dependency is required.

Set the macOS host micro limit to 7,892,144 bytes, one 16 KiB page above
this measurement. The explicit release-target limits do not
change. Measure each release target before changing its limit.

### Runtime descriptors and CLI grants

Stable stripped release builds on macOS arm64; sizes are in bytes.

| Build | `vis-micro` | `vis` |
| --- | ---: | ---: |
| Base `731c0340` | 7,526,048 | 8,656,384 |
| First measurement on that base | 7,542,704 | 8,673,024 |
| After rebase on `296c3824` | 7,659,200 | 8,789,488 |
| With call-owned signals on `0cf5080d` | 7,692,640 | 8,973,088 |

On the same base, the change adds 16,656 bytes to each native executable. It adds runtime descriptor parsing,
CLI grant checks and input pipes, and live View validation checks. It adds
no dependency. The OpenAPI gzip asset grows from 142,703 to 143,322
bytes. The rebase rows also contain other changes
on main. They do not measure the change alone. The most recent build is
40,928 bytes above the previous native host limit. Call-owned signals share
the bounded signal queue, and runtime guidance uses one typed table. The
explicit `aarch64-apple-darwin` release build with version and build metadata
is 7,692,528 bytes. Set only these two macOS arm64 limits to their measured
sizes plus 1%, rounded up.

### Staged runtime manuals

Stable stripped release builds on macOS arm64; sizes are in bytes.

| Build | `vis-micro` | `vis` |
| --- | ---: | ---: |
| Base `baad1d8b` | 7,692,640 | 8,973,088 |
| Staged runtime manuals | 7,692,688 | 8,989,632 |
| Change on that base | +48 | +16,544 |
| After rebase on `da79b850` | 7,775,920 | 9,056,336 |

The rebase row also contains the provider and release changes on main.
The gateway reads pre-rendered pages and resolves aliases in the staged site.
No executable contains the manual. The OpenAPI gzip
asset grows from 143,322 to 143,530 bytes. No dependency changes.

The `f5ddd1bc` base measures 7,759,376 bytes for the host executable. The
manual change on this base measures 7,775,920 bytes, 16,544 more. The compact
alias lookup still measures 7,775,920 after the rebase on `da79b850`. The
host limit was 7,769,567. Set it to the measured size without extra margin.
The explicit-target release build was stopped to free disk space. Its limit
is unchanged. Measure that artifact before publishing it.

### Full edition inference

On the pre-merge base `0535659`, `vis-micro` was 3,630,240 bytes. Adding inference in `7c7e072` did not change
that size. The full macOS arm64 executable was 5,374,144 bytes, an increase
of 1,743,904 bytes over micro (limit: 3 MiB). The [staged libraries](subsystems/inference.md#release-checks)
and models are separate from the executable.

### Provider wire and opt-in WebSocket

Small standard library on macOS arm64, nightly `2026-10-27`. The builds use
the same version and build ID.

| Build | `vis-micro` file | `__TEXT,__text` |
| --- | ---: | ---: |
| Base `ab3dba80` | 6,897,264 | 5,346,684 |
| Provider wire and sign-in changes | 6,897,296 | 5,348,476 |
| Make WebSocket code opt-in | 6,880,624 | 5,331,140 |

The WebSocket step removes 17,336 bytes of text from the provider changes.
The net reduction from the base is 15,544 bytes of text. The executable
is still above the 6,850,000-byte limit. The limit is unchanged. The stock
releases already used HTTP/SSE. Custom hosts can enable the WebSocket path.
No new dependency.

## Wave 6 measurements

The base is `0535659`. All sizes are bytes. Native sizes are stripped release
executables.
A CI run on Ubuntu x86-64 measured the baseline at 5,056,504 bytes. The final Linux
figure, 4,848,896 bytes, is an Ubuntu 24.04 GCC 13 x86-64 cross-build on an arm64
host. The Linux executable was not run.

| Stage | macOS arm64 | Linux x86-64 GCC | Linux x86-64 Zig |
| --- | ---: | ---: | ---: |
| Base | 3,630,256 | 5,056,504 | 5,193,376 |
| Share the native SQLite transaction and dispatch paths | 3,580,352 | — | 5,149,104 |
| Omit unused SQLite options | 3,480,432 | 4,848,896 | — |

A dash means unchanged or not measured. None of these sizes
reaches the product target: 2,500,000 on macOS and 3,200,000 on Linux.
The OpenAPI asset is 142,843 bytes on its own (142,906 when gzip is counted again).

### Rebase on `ad20ce0`

The follow-up includes the settings routes, the native configuration files and
Linux jail from main. The lead measured 3,830,768 bytes on macOS arm64 before these cuts. That baseline is before the
outbound provider join; do not use these limits for the joined build without
measuring it again. The executable builds use the pinned toolchain, the release
profile and `--no-default-features`. Linux arm64 uses Ubuntu 24.04 GCC 13;
Linux x86-64 uses that distribution's GCC 13 cross-compiler. macOS x86-64
uses the macOS SDK on arm64. The cross builds were not run.

| Artifact | Rebased bytes |
| --- | ---: |
| macOS arm64 `vis-micro` | 3,664,448 |
| macOS x86-64 `vis-micro` | 4,379,240 |
| Linux arm64 `vis-micro` | 4,541,480 |
| Linux x86-64 `vis-micro` | 5,164,320 |

`yaml-rust` and its `linked-hash-map` dependency are in the native build only. `regex-lite` comes from `vis-policy`
for the native jail, not from `vis-config`.
The settings catalog is 9,270 bytes of source JSON. Its generated gzip member
is 2,092 bytes; the generated schema is another 3,783 bytes. Both gzip members
are embedded in the native builds.

| Named function text | macOS arm64 |
| --- | ---: |
| `vis-config` | 27,956 |
| Settings routes in `vis-core` | 45,612 |
| `yaml-rust` | 27,652 |
| `linked-hash-map` | 1,160 |
| `regex-lite` (jail policy) | 16,072 |

The `vis-config` total includes 4,392 native bytes for its YAML adapter and
5,240 native bytes for the settings family. These are symbol
spans, not independent link or gzip deltas. A YAML replacement can target the
33,204 named bytes of parser, map and adapter, but must read and write the same
Vis configuration files. Keep policy regex semantics.

### Next size slice

Repeat these probes after the outbound provider join. The figures come from
separate builds and do not add up to a combined saving.

1. Native: use a verified system SQLite build to save about 753,120 executable
   bytes on macOS. This moves the cost into the host library. Verify the SQLite
   feature set, FTS5, version floor and packaging on each release target first.
2. Native: build the standard library for size and remove panic
   location strings. The nightly probe saved 498,224 native bytes on macOS.
   This is not a stable build or a portability result.
3. Native: replace the native YAML parser without losing Vis config support.
   Parser, map and adapter span 33,204 named bytes; savings would be smaller
   after the replacement.

### Where the bytes are

Run `bin/size-report` with LLVM `llvm-nm`, `llvm-objdump`, and `llvm-cxxfilt` on
`PATH`, or set `--llvm-prefix /path/to/llvm/bin/`. This reports sections, crates,
function groups and the largest symbols. For attribution, use `CARGO_PROFILE_RELEASE_STRIP=none`
to build `vis-micro` with the normal release profile.
Give `--sqlite-archive` the `libsqlite3.a` from the same native build. Use `--limit` to change
how many rows each table shows. Do not compare unstripped file sizes to the gate.

The report assigns each body to its named symbol, not to the source of its
inlined code. On Mach-O adjacent symbols delimit spans, which include padding.
Data and unwind sections do not belong to any crate in these tables.

| Base crate or group | macOS text |
| --- | ---: |
| All attributed function bytes | 2,710,308 |
| Bundled SQLite (native only) | 768,228 |
| `core` | 367,420 |
| `vis-core` | 322,560 |
| `vis-gateway` | 260,212 |
| `alloc` | 147,080 |
| `vis-store-sqlite` | 116,112 |
| `std` | 99,292 |
| `tokio` | 91,964 |
| `serde_json` | 58,784 |
| `vis-engine` | 55,984 |
| `ruzstd` | 40,256 |
| `vis-events` | 20,676 |
| `miniz_oxide` | 14,712 |
| `vis-codec` | 26,236 |

| Base function group | macOS text |
| --- | ---: |
| Native worker dispatch and CRUD | 173,692 |
| SQLite connection and transaction | 61,496 |
| `alloc::collections` | 95,188 |
| `core::slice` | 135,500 |
| `vis-core` session routes | 34,736 |
| `vis-core` transcript routes | 40,664 |
| `vis-core` View routes | 36,052 |
| View registry | 25,024 |
| `serde_json::value` | 24,784 |
| `core::fmt` | 24,536 |

`serde_json` values account for only part of the JSON cost. The compiler names
some monomorphizations after their callers or `alloc`. Do not replace serializers
across routes without a separate size and HTTP replay result. The route table already
uses a function pointer with one erased local future per call. The native store
used to instantiate the channel future and transaction logic at each call site.
These paths now share the channel and transaction code; the store results and
SQL operations are unchanged. The worker must box each successful value once.

The native binary has HTTP/1 server and loopback client support. Its named text
has 35,032 bytes in `hyper`, 29,172 in `http`, 5,132 in `bytes`, 2,476 in
`httparse`, 984 in `http-body-util`, 812 in `mio`, 456 in `httpdate`, 232 in
`atomic-waker`, and 148 in `want`. `hyper-util`, `http-body`, and `socket2` have
no distinct named text in this report; some code can be inlined. Tokio's 91,964
bytes also include runtime, I/O, and signal support beyond HTTP. There is no
published TLS choice in this slice: `rustls`, `ring`, and HTTP/2 occur in the
provider test build, not in this default release. A size comparison for an
outbound TLS choice belongs to the production provider join.

### Alternatives

- Bundled SQLite without FTS3, R-Tree, DBSTAT or SOUNDEX saves 99,920 native
  bytes on macOS. FTS5, JSON and the schema stay the same. A local system-SQLite
  link on macOS produced 2,727,312 bytes, but moves code into a platform library
  and does not prove availability of the right features on all supported hosts.
  Keep one bundled engine for this release.
- On `nightly-2026-10-27`, with `-Zlocation-detail=none`,
  `-Zbuild-std=std,panic_abort -Zbuild-std-features=optimize_for_size`
  and the release profile's `panic = "abort"`, bundled `vis-micro` on macOS is 2,982,208 bytes,
  or 498,224 less than stable. These are size probes, not release builds or
  HTTP replay results. The stable build remains the gate. It keeps panic
  location details and does not rebuild the standard library.

## Wave 6 route join

The base is `9d38eba`. Each join reports the stripped micro executable on
macOS arm64 with the pinned stable toolchain.
The x86-64 macOS value is a cross-build; it was not run.

| Stage | macOS arm64 bytes (change) |
| --- | ---: |
| Base `9d38eba` | 3,680,960 |
| Inference `b92f325` | 3,680,960 (+0) |
| Automations, devices and evals `e5e266a` | 3,831,328 (+150,368) |
| Council and Subagents `6ff4a41` | 4,114,384 (+283,056) |
| Extensions and MCP `e1a87b0` | 4,214,512 (+100,128) |
| Native routes and CLI `04956e9` | 4,514,352 (+299,840) |
| Durable settings join and Subagents config fix `f1e7502` | 4,514,384 (+32) |

The macOS x86-64 executable is 5,576,600 bytes. The budgets below use
103% of the measured sizes, rounded up. Windows was not measured.

## Native provider sign-in

With stable Rust on macOS arm64, `vis-micro` is 6,958,720 bytes after the
provider changes, up 16,688 bytes from 6,942,032 at `9e3d656`. The new native
code polls device authorization and accepts OAuth callbacks on loopback.
The provider codec changes also affect this measurement. No dependency or
fixture is linked. The native size gate stays at 7,012,587 bytes.

## Native provider transport

These are full `vis-micro` builds on macOS ARM64 with Rust 1.100.1, the
release profile and no live requests. All TLS rows retain the production
provider fleet, turn host and confined worker from `9d61442`. The four TLS
probes use the Hyper client with HTTP/1.1 and HTTP/2. Only the last row changes
the HTTP client.

| Transport | Stripped bytes | Delta from ring and WebPKI |
| --- | ---: | ---: |
| Hyper, rustls/ring, WebPKI roots | 6,458,288 | 0 |
| Hyper, rustls/ring, platform verifier | 6,393,472 | -64,816 |
| Hyper, rustls/AWS-LC, WebPKI roots | 6,915,424 | +457,136 |
| Hyper, native-tls with ALPN | 5,829,968 | -628,320 |
| Direct HTTP/1.1, rustls/ring, platform verifier | 6,193,600 | -264,688 |

Use the last transport. It keeps TLS 1.2 and TLS 1.3, the ring AES-GCM and
ChaCha20 cipher suites, and system trust. The platform backend of the measured
`native-tls` uses Secure Transport on macOS. It does not support TLS 1.3.
Windows uses SChannel for native TLS; neither this backend nor its size was
tested. Native TLS on Linux would need OpenSSL, from the distribution or
linked into the release. The selected Linux verifier reads the system CA
bundle and does not link OpenSSL; install `ca-certificates` on Linux. Platform
verification uses Security.framework on macOS and the system trust store on
Windows; the TLS protocol still runs in rustls on both systems.

The direct client uses `httparse` for the HTTP head. It streams chunked and
fixed-length bodies, reuses fully read connections, and closes cancelled
ones. It uses HTTP or HTTPS forward proxies from `HTTP_PROXY`, `HTTPS_PROXY`,
`ALL_PROXY` and `NO_PROXY` (or their lower-case forms). HTTPS origin requests
use CONNECT. For TLS trust, it adds the first nonempty PEM bundle from
`VIS_CA_CERT`, `VIS_SYSTEM_CA_CERT`, `SSL_CERT_FILE` or `CURL_CA_BUNDLE` to
system trust. An explicit but invalid bundle is an error. Other key store
formats are not accepted without a PEM bundle.

All five scripted provider styles completed text and tool turns over
HTTP/1.1. The provider protocol paths use JSON or SSE over HTTP; none of those
wire formats needs HTTP/2. This does not verify custom endpoints which refuse
HTTP/1.1, and no live provider was called. The optional `ws` transport keeps
its tested WebSocket framing; it is not linked in the default release. The
Codex handler uses HTTP SSE when the WebSocket path is unavailable. The Responses fixture proves the SSE
framing, not Codex OAuth or socket continuation.
The earlier isolated WebSocket size probe added 66,640 bytes with the old
transport. No change was made to the gateway's inbound HTTP server.

The base at `35a597d` measured 3,830,768 bytes native. The selected native
build adds 2,362,832 bytes before the separate size slice. It does not meet
the 4.5 MB integration target yet.

### Native text by owner

An unstripped macOS ARM64 release of `b8d7488` was 11,317,304 bytes;
`llvm-strip --strip-all` left 6,226,912 bytes. The Mach-O `__text` section
was 4,382,184 bytes. This table groups symbol extents by the Rust crate name
or native symbol name. LTO inlines across these boundaries, so these numbers
are not the bytes saved if a dependency is removed.

| Owner | Text bytes |
| --- | ---: |
| Unassigned shims and native code | 649,832 |
| Rust `core`, `alloc`, and `std` | 955,860 |
| SQLite C code | 364,716 |
| `vis_core` | 342,572 |
| `vis_gateway` (store: 176,368) | 319,328 |
| `regex_automata`, `regex_syntax`, and `aho_corasick` | 255,880 |
| `rustls` and `ring` | 218,508 |
| `vis_store_sqlite` | 115,220 |
| `vis_tools` | 107,460 |
| `tokio` | 97,052 |
| `vis_providers_native` | 92,848 |
| `vis_providers` | 85,968 |
| `serde_json` | 85,372 |

The two largest constant sections were 1,063,240 and 369,568 bytes.
Size work should count data and generated tables, not only text. Tools now
retain the full Unicode regex syntax but omit the optional faster engines
in production. The schema-test graph still enables them.

### Joined build at the new pin

Both revisions use Rust 1.100.1, the release profile and `--no-default-features`
for `vis-micro` on macOS ARM64.

| Artifact | Base `9d38eba` | Join `a88fd6d` | Change |
| --- | ---: | ---: | ---: |
| Stripped `vis-micro` | 3,680,960 | 6,077,280 | +2,396,320 |

`vis-micro` is 1,577,280 bytes
above the 4,500,000-byte join target and does not pass the 3,847,671-byte
macOS gate. `SIZES` is unchanged. The native build retains the provider
fleet, TLS 1.2/1.3, the confined worker, bundled SQLite and Unicode regex.

The named native build is 11,039,864 bytes. Stripping that build with
`llvm-strip --strip-all` leaves 6,077,056 bytes; use the normal
release build above for the gate. The matching SQLite archive was supplied to
`bin/size-report`. The two largest constant sections are 1,063,240 and
369,632 bytes. Text by owner:

| Owner | Text bytes |
| --- | ---: |
| Rust `core`, `alloc`, and `std` | 939,872 |
| SQLite C code | 678,112 |
| `vis_core` | 344,660 |
| `vis_gateway` | 257,728 |
| `regex_automata`, `regex_syntax`, and `aho_corasick` | 255,324 |
| Unassigned shims and native code | 240,084 |
| `rustls` and `ring` | 218,392 |
| `vis_store_sqlite` | 152,536 |
| `vis_tools` | 107,252 |
| `tokio` | 93,260 |
| `vis_providers_native` | 92,520 |
| `serde_json` | 87,568 |
| `vis_providers` | 85,744 |
| Other named text | 694,748 |
| Total `__text` | 4,247,800 |

Store dispatch accounts for 112,564 bytes of `vis_gateway` text. The turn
host accounts for 34,460 bytes. These are named symbol spans, not
size savings if code moves or a dependency is removed. The archive helps
identify SQLite functions that otherwise appear in the unassigned row.
The prior system SQLite and standard library probes still need release and
HTTP replay checks on the joined targets. Neither one alone closes this gap.

## Wave 6 production join

The production join adds the native provider fleet, the fenced turn host and
confined workers to the route join.

| Artifact | Before production join | After the join | Change |
| --- | ---: | ---: | ---: |
| macOS arm64 `vis-micro` | 4,514,384 | 6,893,648 | +2,379,264 |
| macOS x86-64 `vis-micro` (cross-build) | 5,576,600 | 8,670,968 | +3,094,368 |
| macOS arm64 `vis` | 6,241,408 | 7,857,152 | +1,615,744 |
| Linux arm64 `vis-micro` (GNU cross-build) | Not measured | 8,657,264 | — |
| Linux x86-64 `vis-micro` (GNU cross-build) | Not measured | 10,516,968 | — |

The full executable adds 963,504 bytes to micro; external inference assets
are not part of this count. Both Linux builds use
Zig 0.16.0 for C and GCC 11 with the GNU linker from Ubuntu 22.04. Both
need glibc 2.34. Only
`--version` was run on Linux arm64. Neither x86-64 executable was run here.
The macOS arm64 micro is 2,393,648 bytes above the 4,500,000-byte target.


### Wave 6 replay

The before values are the measured production join at `f6eaa6b`.
The after values are from `bin/check` at `4074d77` on macOS arm64.

| Artifact | Before | After | Change |
| --- | ---: | ---: | ---: |
| `vis-micro` | 6,893,648 | 6,893,744 | +96 |
| `vis` | 7,857,152 | 7,857,248 | +96 |

The absent-backend media reads add a 1,329-byte gzip member for the built-in
voice metadata, plus the media status and error code. The replay changes
add no dependency and keep both budgets unchanged.
## Second size slice

Baseline from `0b05f50`, Rust 1.100.1, stripped macOS arm64 release:
6,077,296 bytes.

| Change | Before | After | Saved |
| --- | ---: | ---: | ---: |
| Compress the native schema | 6,077,296 | 6,027,792 | 49,504 |
| Omit unused SQLite interfaces | 6,027,792 | 5,991,936 | 35,856 |
| Match literal grep without a regex | 5,991,936 | 5,991,936 | 0 |
| Opt-in small standard library | 5,991,936 | 5,175,888 | 816,048 |

Use `bin/size-report --macho-constants --asset <file>` for native data.
The baseline has 1,063,240 bytes in `__TEXT,__const`, 369,632 in
`__DATA_CONST,__const`, and 114,741 in `__TEXT,__cstring`. Exact byte
matching finds one copy each of the OpenAPI gzip (143,030), SQLite schema
(70,567), View rules gzip (8,147), settings schema gzip (3,783), and
settings catalog gzip (2,092). The native schema now uses 16,149 bytes of
DEFLATE. The store inflates it only to install a new generation-27 store.
The decoded SQL is byte for byte the same.

The named span starting at ring's P-256 precomputation is 151,552 bytes and
the Curve25519 precomputation span is 24,576 bytes. SQLite has named parser
and FTS5 tokenizer tables. The Rust standard library has Unicode and
number-conversion tables. The regex tables and route descriptors include
unnamed data. A span from a symbol to its neighbor can include unrelated
bytes. For example, the span at `serde_json::read::HEX1` is 388,302 bytes:
that is not the size of its small hex table. The provider presets are Rust
tables; `models.dev.json` is not embedded by the production build. CA roots
come from the platform trust store unless the administrator adds a PEM file.

The SQLite build drops the load-extension, deprecated, trace, progress,
shared-cache and explain interfaces. It also disables memory status and
legacy double-quoted SQL strings. The gateway prepares fixed statements;
it does not expose a SQL console. Keep serialized SQLite, separate read
connections, WAL, the authorizer, window functions, JSON, triggers and FTS5.

The macOS SDK system library produces 5,274,784 bytes instead of 6,027,792
with the schema cut alone. The 753,008-byte saving moves code into the OS.
The probe uses `/usr/lib/libsqlite3.dylib` on macOS 27.2.1 (SQLite 3.54.0)
and matches the 50 required recorded exchanges. It does not show that the
library works down to the macOS 11 deployment target. For example, SQLite
3.32 cannot execute the `RETURNING` in the store's statements. Keep the
bundled library on macOS, Linux and Windows until the supported platform
versions and SQLite features are verified. No system SQLite is needed to
install or run the default release.

In literal grep, a term with uppercase letters is
case-sensitive. Other terms and lines are lowercased before a literal match.
For example, `sum` does not match `ſum`. The Unicode regex engine still owns
regular expressions such as `\p{Lu}`. `regex` has default features off, but
`ignore` and `globset` still enable the shared `regex-automata` engines for
Git ignore rules. Removing faster engines from the direct `regex` dependency
again does not remove them from the native dependency graph.

`VIS_RELEASE_STD=small` keeps the stable release as the default. It builds
with the pinned nightly, its size-optimized standard library, no panic
locations, and immediate abort. On this base, it also builds a 4,475,280-byte
probe with the macOS SDK system SQLite instead of bundled SQLite. Both
nightly native builds match 50 required recorded exchanges. The bundled build
passes the scripted styles, restart and graceful stop, released SDK and
installed TUI.
The system build is a measurement only. It hits 4,500,000 bytes on the test
host, but does not support the full deployment range shown in its Mach-O.

On `5a36091` the same stable native build measures 5,991,952 bytes. The
worker now sends the erased job and its reply channel in the same queue
item. This removes one heap allocation per call. The typed constraint
check replaces debug formatting on the error path. Mach-O `__text` falls
from 4,230,416 to 4,229,792 bytes, but executable page alignment keeps the
stripped file at 5,991,952 bytes.

Rebased on `5a36091` with the store worker change:

| Artifact | Stable | Small standard library | Saved |
| --- | ---: | ---: | ---: |
| macOS arm64 `vis-micro`, bundled SQLite | 5,991,952 | 5,175,904 | 816,048 |
| macOS x86-64 `vis-micro` | 7,409,592 | — | — |
| Ubuntu 24.04 arm64 GCC 13 `vis-micro` | 7,490,584 | — | — |
| Ubuntu 24.04 x86-64 GCC 13 `vis-micro` | 8,891,648 | — | — |

The macOS x86-64 SDK cross-build passes 50 required recorded exchanges under
Rosetta. The Ubuntu 24.04 arm64 build passes the same set in the Linux VM.
The Ubuntu 24.04 x86-64 executable is a GCC cross-build and was not run.
Do not use the Zig probe (9,025,680 x86-64 bytes) as a GCC size baseline.
These are pre-join figures, not the current release limits.

The opt-in build keeps bundled SQLite and the same release layout. An
internal Rust panic aborts without a message, source location or panic
hook. A host crash report can show the abort and instruction addresses,
but not the missing Rust panic text. A new nightly pin needs fresh
measurements and HTTP replay checks.

The nightly system SQLite probe on this base is 4,475,296 bytes. It reaches
the target on the test host only. The bundled build misses 4,500,000 by
675,904 bytes even with the nightly profile. No route, provider style,
SQLite feature required by the store, or compatibility check was removed.

## Wave 6 production join

The production join adds the native provider fleet, the fenced turn host and
confined workers to the route join.

| Artifact | Before production join | After the join | Change |
| --- | ---: | ---: | ---: |
| macOS arm64 `vis-micro` | 4,514,384 | 6,893,648 | +2,379,264 |
| macOS x86-64 `vis-micro` (cross-build) | 5,576,600 | 8,670,968 | +3,094,368 |
| macOS arm64 `vis` | 6,241,408 | 7,857,152 | +1,615,744 |
| Linux arm64 `vis-micro` (GNU cross-build) | Not measured | 8,657,264 | — |
| Linux x86-64 `vis-micro` (GNU cross-build) | Not measured | 10,516,968 | — |

The full executable adds 963,504 bytes to micro; external inference assets
are not part of this count. Both Linux builds use
Zig 0.16.0 for C and GCC 11 with the GNU linker from Ubuntu 22.04. Both
need glibc 2.34. Only
`--version` was run on Linux arm64. Neither x86-64 executable was run here.
The macOS arm64 micro is 2,393,648 bytes above the 4,500,000-byte target.

### Size cuts on the full join

On `d10880c`, with the schema, SQLite and store worker cuts, stable Rust
produces 6,808,336 bytes for macOS arm64 `vis-micro` and 7,755,280 bytes
for `vis`. This saves 85,312 and 101,872 bytes, in that order, from
`f6eaa6b`.

| Owner in the macOS arm64 micro build | Named text bytes |
| --- | ---: |
| Rust `core`, `alloc`, and `std` | 1,101,664 |
| Bundled SQLite C code | 648,268 |
| `vis_core` | 620,240 |
| `vis_gateway` (store: 178,312) | 391,596 |
| `regex_automata`, `regex_syntax`, and `aho_corasick` | 255,196 |
| `rustls` and `ring` | 218,216 |
| `vis_store_sqlite` | 203,212 |

These are symbol spans, not link savings. The Mach-O executable has
4,933,876 bytes of text, 1,048,204 in `__TEXT,__const`, 399,168 in
`__DATA_CONST,__const`, and 120,311 in `__TEXT,__cstring`. The 143,030-byte
OpenAPI gzip occurs once. The ring P-256 span stays at 151,552 bytes.

The pinned small standard library cuts macOS arm64 micro from 6,808,336
bytes to 5,925,872 (-882,464). This is still 1,425,872 bytes above the
4,500,000-byte target. The SDK system SQLite probe drops another 700,624
bytes to 5,225,248. It also misses the target, and it does not support
macOS 11. Keep bundled SQLite. Stable and small micro pass the 155
required recorded exchanges and the native end-to-end checks for all five
provider styles, confined tools, restart, shutdown, SDK 0.9.2, and the
installed TUI. The SDK system SQLite probe also passes those checks on
the test host. The small full executable is 6,839,072 bytes (-916,208) and
starts its version command. This does not stage or test inference models.

The Ubuntu 22.04 GCC 11 x86-64 cross-build measures 10,292,592 bytes on
stable and 8,971,048 with the small standard library when neither binary
includes a build ID. It saves 1,321,544 bytes. These executables were not
run. The Linux x86-64 release budget uses this stable GCC 11 measurement.
The x86-64 release-profile build needs glibc 2.34. An attempt to add the
build ID reused Ubuntu 24.04 Cargo artifacts; it is not the release baseline.

The next measured options, in size order, are the small standard library,
SQLite deployment, then native regex. The earlier smaller regex probe
fails the Unicode fixture. The remaining store dispatch and connection
paths have 178,312 and 136,416 named text bytes. Native route and port code
has more monomorphizations, but moving that code to a lazy module would
also change the release layout. Measure the executable and the complete
package, and check the HTTP replay before choosing that design. Keep TLS 1.2 and
1.3 and the platform trust checks. These spans and probe deltas do not add
up to a combined saving.

| macOS arm64 probe | Stripped bytes |
| --- | ---: |
| Before the full join: `opt-level = "s"` for `vis-core` | 6,484,992 |
| Before the full join: `opt-level = "s"` for `vis-store-sqlite` | 6,172,192 |
| Before the full join: `opt-level = "s"` for `vis-gateway` | 9,195,440 |
| Before the full join: explicit `-dead_strip` | 5,991,952 |
| After the full join: `force-unwind-tables=no` on the application crate | 6,808,336 |
| After the full join: `-no_function_starts` | 6,762,384 |

Keep `opt-level = "z"`: the package overrides grow the file. The explicit
`-dead_strip` and unwind-table flags save no file bytes in their probes.
Without Mach-O function starts, the signed file is 45,952 bytes smaller,
but host debugging has less information in a stripped file. Keep the
current linker configuration. The cold HTTP error builder probe increases
the file by 32 bytes, to 6,808,368. Keep the existing builder.

On the earlier named macOS arm64 baseline, Apple strip leaves 6,087,752
bytes, LLVM strip leaves 6,077,072, and the normal Rust release is
6,077,296. All three pass code-signature verification. Keep the normal
Rust strip step. The Linux GNU link already passes `--gc-sections`.
On x86-64, LLD 14 links the same inputs to 10,344,400 bytes without ICF
and 10,176,432 with `--icf=all` (-167,968). Both need glibc 2.34. They
were not run, and aggressive ICF can change function address identity.
Keep the default Linux linker.

## Wave 6 host bindings

These are stripped macOS arm64 release sizes.
Changes are from the preceding row. The MCP client links I/O for configured
HTTP and confined stdio servers. The extension callback uses the same worker
bridge. Neither opens a connection on gateway startup. The automation row links native event and relay delivery, which do not
send a request until an automation or client uses them.

| Binding | `vis-micro` | `vis` |
| --- | ---: | ---: |
| Before host bindings | 6,893,648 | 7,857,152 |
| Council and Subagents | 6,944,032 (+50,384) | 7,907,520 (+50,368) |
| MCP and client callbacks | 7,010,832 (+66,800) | 7,990,736 (+83,216) |
| Automation callbacks and relay alerts, after rebase | 7,027,456 (+16,624) | 8,007,376 (+16,640) |
| Session file read grants | 7,077,376 (+49,920) | 8,040,752 (+33,376) |
| Session file read grants on `f529eb9` | 6,975,568 | 7,955,488 |
| Direct Web Push on `f529eb9` | 6,992,256 (+16,688) | 7,972,176 (+16,688) |
| Same bindings on `9e3d656` with guest input and native turn restart | 7,075,456 (+83,200) | 8,038,832 (+66,656) |
| HTTP replay and terminal turn reads on `6bf8698` | 7,108,896 (+33,440) | 8,072,240 (+33,408) |

The Web Push code is native only. It adds P-256 signing, ECDH, AES-GCM,
and a public-address TLS send path. TLS already links `ring`. The host
build on `9e3d656` includes the shared input callback and the native turn
restart path. The earlier micro build on `f529eb9` was 20,331 bytes below
the old limit. The build on `9e3d656` is 62,869 bytes above that limit.

The replay row includes the native `/cd` turn, settled turn and metrics
projections, and shared event state. The replay worker and rendered manual
are sidecars and do not add bytes to the executable.

## Budgets

| Date | Budget | Old | New | Reason |
| --- | --- | ---: | ---: | --- |
| 2026-12-04 | `vis_micro` | none | 4,194,304 | First native budget; the measured value is 2,746,896. |
| 2026-12-04 | `vis_micro_linux` | none | 5,242,880 | The Linux x86-64 executable of `4533871` is 4,660,600 bytes; the macOS arm64 one is 3,396,880. One budget for both made the Linux gate fail. |
| 2026-12-04 | `vis_micro`, `vis_micro_aarch64_apple_darwin` | 4,194,304 | 3,847,671 | 3,664,448 measured on macOS arm64. |
| 2026-12-04 | `vis_micro_x86_64_apple_darwin` | 4,194,304 | 4,598,202 | 4,379,240 measured on the rebased x86-64 build. The provisional limit used the arm64 budget and was already below this measurement. |
| 2026-12-04 | `vis_micro_linux`, `vis_micro_x86_64_unknown_linux_gnu` | 5,242,880 | 5,422,536 | 5,164,320 measured. The rebased Linux x86-64 build links native settings and Linux jail support. It is 315,424 bytes larger than the pre-rebase size-slice build. |
| 2026-12-04 | `vis_micro_aarch64_unknown_linux_gnu` | 5,242,880 | 4,768,554 | 4,541,480 measured on Linux arm64. |
| 2026-12-04 | `vis_micro`, `vis_micro_aarch64_apple_darwin`; `vis_micro_x86_64_apple_darwin` | 3,847,671; 4,598,202 | 4,649,816; 5,743,898 | Wave 6 route join. See the measured changes per slice above. |
| 2026-12-04 | every `vis_micro*` key | old | old + 2,500,000 | The production join links the provider fleet, the direct HTTP/1.1 client with rustls and ring, the turn host and the confined worker into the default executable: macOS arm64 3,680,960 -> 6,077,280 (+2,396,320). The executable now runs real turns. The target for the joined macOS arm64 executable is 4,500,000; slice `size2` cuts toward it (regex engines 255,880 text bytes, constant sections 1,063,240 and 369,568, SQLite, std). |
| 2026-12-04 | `vis_micro`, `vis_micro_aarch64_apple_darwin`; `vis_micro_x86_64_apple_darwin`; `vis_micro_aarch64_unknown_linux_gnu`; `vis_micro_linux`, `vis_micro_x86_64_unknown_linux_gnu` | 6,347,671; 7,098,202; 7,268,554; 7,922,536 | 7,100,458; 8,931,098; 8,916,982; 10,832,478 | Measured production join plus 3%, rounded up. The route table above gives the change from each wave 6 slice. |
| 2026-12-04 | `vis_micro`, `vis_micro_aarch64_apple_darwin` | 7,100,458 | 7,012,587 | 6,808,336 measured after the cuts, plus 3% rounded up. |
| 2026-12-04 | `vis_micro`, `vis_micro_aarch64_apple_darwin` | 7,012,587 | 7,287,720 | 7,075,456 measured on `9e3d656`, plus 3% rounded up. See the host binding rows for MCP and client callbacks, automation and relay alerts, file read grants and Web Push. The change from the same bindings on `f529eb9` to the guest input and restart base is +83,200. |
| 2026-12-04 | `vis_micro_x86_64_apple_darwin` | 8,931,098 | 8,839,658 | 8,582,192 measured with the macOS SDK, plus 3% rounded up. The cross-build passes 155 required recorded exchanges under Rosetta. |
| 2026-12-04 | `vis_micro_linux` | 10,832,478 | 10,601,321 | 10,292,544 measured with Ubuntu 24.04 GCC 13, plus 3% rounded up. This is the Linux CI toolchain, not the release toolchain. |
| 2026-12-04 | `vis_micro_aarch64_unknown_linux_gnu` | 8,916,982 | 8,753,254 | 8,498,304 measured with Ubuntu 22.04 GCC 11, plus 3% rounded up. This executable needs glibc 2.34 and passes the 155 required recorded exchanges in the Linux VM. |
| 2026-12-04 | `vis_micro_x86_64_unknown_linux_gnu` | 10,832,478 | 10,601,370 | 10,292,592 measured with Ubuntu 22.04 GCC 11, plus 3% rounded up. This cross-build needs glibc 2.34 and was not run. |
| 2026-12-04 | `vis_micro_x86_64_pc_windows_msvc` | 7,742,880 | 7,201,101 | Hosted MSVC measurement after the size cuts: 6,991,360 bytes plus 3%, rounded up. |
| 2026-12-04 | `vis_micro` | 7,287,720 | 7,270,499 | 7,058,736 measured on macOS arm64 with the size cuts, plus 3% rounded up. |
| 2026-12-04 | `vis_micro_aarch64_apple_darwin` | 7,287,720 | 7,270,400 | 7,058,640 measured with the explicit macOS arm64 release target and release build metadata, plus 3% rounded up. |
| 2026-12-04 | `vis_micro` | 7,270,499 | 7,270,515 | 7,058,752 measured on `6bf8698` with the size cuts, plus 3% rounded up. |
| 2026-12-04 | `vis_micro_aarch64_apple_darwin` | 7,270,400 | 7,270,416 | 7,058,656 measured with the explicit release target on `6bf8698` with the size cuts, plus 3% rounded up. |
| 2026-12-05 | `vis_micro` | 7,270,515 | 7,365,211 | Local extension install and worker admission, MCP handles and reconnect, and MCP OAuth PKCE and refresh. macOS arm64: 7,192,192 to 7,292,288 (+100,096). New limit: measured size plus 1%, rounded up. |
| 2026-12-05 | `vis_micro_aarch64_apple_darwin` | 7,270,416 | 7,365,114 | Same changes, with the explicit macOS arm64 release target and release build metadata: 7,192,096 to 7,292,192 (+100,096). New limit: measured size plus 1%, rounded up. |
| 2026-12-05 | `vis_micro` | 7,651,712 | 7,769,567 | Runtime presentation, CLI grants, live View checks, and call-owned extension signals. The stripped host build on `0cf5080d` with these changes is 7,692,640 bytes. New limit: measured size plus 1%, rounded up. |
| 2026-12-05 | `vis_micro_aarch64_apple_darwin` | 7,651,712 | 7,769,454 | Same source, explicit target with release build metadata: 7,692,528 bytes. New limit: measured size plus 1%, rounded up. |
| 2026-12-05 | `vis_micro_aarch64_apple_darwin_small` | 6,864,080 | 6,850,000 | Share the Council publish future and read Zstandard frames directly. The `d01232b5` base measures 6,864,096 bytes here; the cut lowers it to 6,830,576 bytes. The new limit leaves 19,424 bytes above the measurement. |

## Hosted native smoke tests

The Ubuntu 24.04 jobs test both editions with the jail and the SDK. The
Windows Server 2025 job tests a `vis-micro` text turn without a jail.
A CI run measured these CI executables at `14b15e3`, not the release bundles.

| Hosted target | `vis-micro` | `vis` |
| --- | ---: | ---: |
| Linux x86-64 (GNU) | 10,456,632 | 11,934,168 |
| Linux arm64 (GNU) | 8,670,288 | 9,916,312 |
| Windows x86-64 (MSVC) | 6,991,360 | Not built |

## Native release measurements

`bin/release` checks the stripped `vis-micro` executable against the target
key in `SIZES`. It does not count the jail or inference assets in that budget.
The table below preserves earlier archive measurements. The executable budgets
use the toolchain measurements above where available. The Windows budget uses
the hosted MSVC build; no Windows archive was tested.

| Target | Limit at test time | Micro executable | Micro archive | Full executable | Full archive |
| --- | ---: | ---: | ---: | ---: | ---: |
| macOS arm64 | 4,194,304 | 3,630,224 | 2,160,571 | 3,630,224 | 2,160,569 (stub) |
| macOS x86-64 | 4,194,304 | Not measured | Not measured | Not measured | Not measured |
| Linux arm64 (GNU) | 5,242,880 | 4,411,272 | 2,768,008 | 4,411,272 | 2,768,252 (stub) |
| Linux x86-64 (GNU) | 5,242,880 | 4,660,600 at `4533871` | Not measured | Not measured | Not measured |
| Windows x86-64 (MSVC) | 5,242,880 | Not measured | Not measured | Not measured | Not measured |

The arm64 rows are local `0.9.2` tests using the pinned Rust toolchain, before
inference was linked. Archive sizes include licenses and the required jail
files. Linux arm64 costs 781,048 executable bytes more than macOS arm64 in
these tests. Its native executable needs glibc 2.34, below the 2.35 limit.
The GNU build can load the pinned jail and worker shared libraries. A static
musl executable cannot load them; a dynamic musl build would need new pins
for them and for the inference sidecars. No musl release size is claimed.

## Third size slice: joined attribution

Baseline: `f529eb9`, Rust 1.100.1, macOS arm64, stable release profile.
The stripped executable is 6,875,344 bytes. The two tables use named, unstripped
artifacts from the same source. They show native `__text` spans, including
alignment.
The named owner can contain code that the compiler inlined from another crate.
A name not present in the module is not proof that its code was removed.

Use `CARGO_PROFILE_RELEASE_STRIP=none bin/build --release -p vis-gateway
--bin vis-micro`. Run `bin/size-report --limit=40 --macho-constants`
with the LLVM tool prefix and the archive from the same SQLite build.
The constant columns assign only exact copies of the OpenAPI and settings
assets and the encoded native schema. The linker does not preserve reliable
owners for the other data bytes. A span from a named constant to the next
symbol can contain unrelated anonymous objects; it is not that constant's size.

For the IR tables, use `cargo-llvm-lines` 0.4.48 and `CARGO_PROFILE_RELEASE_LTO=fat`.
Run `cargo llvm-lines --release -j2 -p vis-gateway --bin vis-micro`.
The output counts IR function copies before LLVM optimization, not unique type
arguments or linked bytes. Cargo emits 57,493 copies in the native executable report.

Total macOS: 4,990,832 text, 1,571,179 constants.

| Name | macOS text | macOS constants |
| --- | ---: | ---: |
| `vis_core` | 654,656 | 142,741 |
| `unassigned` | — | 1,406,582 |
| `core` | 675,920 | — |
| `alloc` | 283,036 | — |
| `sqlite` | 648,456 | — |
| `vis_gateway` | 401,004 | — |
| `(C, shim or unknown)` | 300,524 | — |
| `vis_store_sqlite` | 203,404 | 16,149 |
| `serde_json` | 96,624 | — |
| `std` | 149,892 | — |
| `regex_automata` | 137,916 | — |
| `rustls` | 131,948 | — |
| `ruzstd` | 42,996 | — |
| `vis_tools` | 106,128 | — |
| `tokio` | 99,464 | — |
| `vis_providers` | 93,176 | — |
| `vis_providers_native` | 92,336 | — |
| `ring` | 86,416 | — |
| `vis_config` | 30,064 | 5,707 |
| `regex_syntax` | 60,672 | — |
| `hashbrown` | 27,772 | — |
| `aho_corasick` | 56,432 | — |
| `vis_engine` | 54,692 | — |
| `vis_events` | 20,608 | — |
| `vis_codec` | 24,292 | — |
| `vis_model` | 49,216 | — |
| `miniz_oxide` | 19,784 | — |
| `vis_guest_native` | 47,532 | — |
| `http` | 33,624 | — |
| `hyper` | 33,464 | — |
| `vis_guest` | 32,128 | — |
| `gimli` | 30,656 | — |
| `vis_tools_native` | 30,508 | — |
| `yaml_rust` | 27,472 | — |
| `indexmap` | 8,636 | — |
| `rustc_demangle` | 19,868 | — |
| `rusqlite` | 19,320 | — |
| `regex_lite` | 17,484 | — |
| `vis_jail_native` | 15,696 | — |
| `vis_cli` | 13,548 | — |
| `addr2line` | 10,072 | — |
| `webpki` | 10,060 | — |
| `serde` | 8,512 | — |
| `sha2` | 1,956 | — |
| `vis_events_native` | 7,088 | — |
| `tokio_rustls` | 6,884 | — |
| `base64` | 6,512 | — |
| `memchr` | 5,584 | — |
| `bytes` | 4,976 | — |
| `vis_micro` | 4,472 | — |
| `globset` | 4,404 | — |
| `serde_core` | 1,660 | — |
| `rustls_pki_types` | 4,072 | — |
| `digest` | 1,652 | — |
| `vis_policy` | 3,808 | — |
| `zmij` | 1,460 | — |
| `httparse` | 3,260 | — |
| `rustls_platform_verifier` | 3,004 | — |
| `itoa` | 836 | — |
| `regex` | 2,428 | — |
| `hyper_util` | 2,304 | — |
| `object` | 2,304 | — |
| `rustc` | 672 | — |
| `vis_contract` | 600 | — |
| `rustix` | 1,628 | — |
| `twox_hash` | 400 | — |
| `mio` | 1,184 | — |
| `linked_hash_map` | 1,112 | — |
| `signal_hook_registry` | 976 | — |
| `ipnet` | 964 | — |
| `http_body_util` | 952 | — |
| `smallvec` | 936 | — |
| `ahash` | 860 | — |
| `core_foundation` | 816 | — |
| `compiler_builtins` | 780 | — |
| `security_framework` | 764 | — |
| `generic_array` | 156 | — |
| `percent_encoding` | 544 | — |
| `httpdate` | 452 | — |
| `hashlink` | 448 | — |
| `bstr` | 396 | — |
| `getrandom` | 304 | — |
| `untrusted` | 276 | — |
| `libsqlite3_sys` | 252 | — |
| `atomic_waker` | 228 | — |
| `want` | 148 | — |
| `subtle` | 128 | — |
| `zeroize` | 84 | — |
| `ignore` | 76 | — |
| `errno` | 24 | — |

<details>
<summary>Top-level module spans</summary>

| Name | macOS text | macOS constants |
| --- | ---: | ---: |
| `unassigned` | — | 1,406,582 |
| `SQLite / FTS and API` | 648,456 | — |
| `alloc::collections` | 185,140 | — |
| `core::slice` | 254,812 | — |
| `C, shim or unknown` | 300,524 | — |
| `core::ptr` | 153,744 | — |
| `core::iter` | 111,440 | — |
| `vis_gateway::store` | 178,380 | — |
| `vis_core::agents` | 87,972 | — |
| `vis_core::routes::transcripts` | 61,236 | — |
| `vis_core::routes::docs` | 1,492 | 142,741 |
| `alloc::vec` | 42,216 | — |
| `vis_store_sqlite::connection` | 136,620 | — |
| `vis_core::routes::sessions` | 46,156 | — |
| `vis_core::routes::settings` | 44,736 | — |
| `vis_core::routes::views` | 34,836 | — |
| `serde_json::value` | 44,508 | — |
| `vis_core::automation` | 30,008 | — |
| `tokio::runtime` | 71,056 | — |
| `std::sys` | 70,300 | — |
| `vis_core::views::ViewRegistry` | 24,812 | — |
| `ruzstd::decoding` | 24,092 | — |
| `regex_automata::meta` | 62,572 | — |
| `vis_core::routes::events` | 26,704 | — |
| `vis_gateway::client` | 57,704 | — |
| `vis_core::council` | 25,576 | — |
| `vis_core::routes::speech` | 19,808 | — |
| `ring / C and assembly` | 50,724 | — |
| `vis_providers_native::routes::Routes` | 49,384 | — |
| `rustls::msgs` | 48,696 | — |
| `hashbrown::raw` | 23,772 | — |
| `core::fmt` | 25,708 | — |
| `vis_core::routes::mcp` | 19,296 | — |
| `rustls::client` | 43,668 | — |
| `vis_gateway::turns` | 43,592 | — |
| `serde_json::de` | 28,268 | — |
| `core::option` | 35,224 | — |
| `vis_model::driver` | 42,348 | — |
| `core::str` | 18,512 | — |
| `vis_providers::codec` | 40,680 | — |
| `vis_core::routes::decisions` | 14,688 | — |
| `core::num` | 15,672 | — |
| `vis_core::mcp` | 19,156 | — |
| `vis_core::views::materialize` | 15,040 | — |
| `vis_core::routes::files` | 9,708 | — |
| `regex_automata::nfa` | 32,544 | — |
| `vis_engine::driver` | 32,020 | — |
| `vis_gateway::host` | 31,900 | — |
| `regex_syntax::hir` | 31,120 | — |
| `gimli::read` | 30,656 | — |
| `vis_core::routes::extensions` | 16,816 | — |
| `vis_core::routes::projects` | 10,988 | — |
| `vis_tools::shell` | 30,012 | — |
| `vis_config::settings` | 5,092 | 1,957 |
| `vis_codec::storage` | 12,528 | — |
| `vis_core::routes::automations` | 13,428 | — |
| `miniz_oxide::deflate` | 11,460 | — |
| `vis_tools::native` | 27,580 | — |
| `vis_core::extensions` | 8,056 | — |
| `ruzstd::encoding` | 11,584 | — |
| `hyper::proto` | 26,324 | — |
| `http::header` | 25,948 | — |
| `vis_config::files` | 12,472 | — |
| `vis_gateway::server` | 25,228 | — |
| `regex_syntax::ast` | 24,916 | — |
| `vis_gateway::NativeLocal` | 24,428 | — |
| `vis_core::Gateway` | 10,940 | — |
| `vis_core::routes::groups` | 8,840 | — |
| `vis_tools_native::session` | 22,312 | — |
| `vis_core::routes::agents` | 8,240 | — |
| `vis_providers_native::credentials` | 21,336 | — |
| `vis_core::routes::devices` | 8,788 | — |
| `std::sync` | 20,576 | — |
| `miniz_oxide::inflate` | 7,688 | — |
| `alloc::raw_vec` | 9,152 | — |
| `regex_automata::hybrid` | 19,292 | — |
| `vis_core::routes::gateway` | 7,232 | — |
| `vis_guest::runtime` | 18,940 | — |
| `vis_events::hub` | 5,896 | — |
| `vis_providers::limits` | 18,624 | — |
| `vis_config::schema` | 4,868 | 3,750 |
| `regex_automata::util` | 18,144 | — |
| `vis_gateway::events` | 17,724 | — |
| `vis_core::routes::voice` | 5,688 | — |
| `serde_json::map` | 224 | — |
| `indexmap::map` | 6,452 | — |
| `alloc::string` | 7,916 | — |
| `vis_core::http` | 6,396 | — |
| `vis_store_sqlite::schema` | — | 16,149 |
| `aho_corasick::nfa` | 16,116 | — |
| `rustls::crypto` | 16,056 | — |
| `vis_core::routes::web` | 6,496 | — |
| `vis_engine::queue` | 14,940 | — |
| `std::backtrace_rs` | 14,884 | — |
| `vis_core::store` | 6,484 | — |
| `rustc_demangle::v0` | 14,152 | — |
| `vis_tools::Tools` | 13,996 | — |
| `core::cell` | 11,292 | — |
| `std::path` | 10,236 | — |
| `aho_corasick::packed` | 13,504 | — |
| `vis_guest_native::worker` | 13,424 | — |
| `alloc::rc` | 7,780 | — |
| `vis_events::event` | 5,132 | — |
| `core::ops` | 3,884 | — |
| `vis_tools::attachments` | 12,792 | — |
| `vis_core::routes::evals` | 4,748 | — |
| `vis_guest_native::legacy` | 12,224 | — |
| `yaml_rust::parser` | 12,060 | — |
| `core::io` | 9,044 | — |
| `regex_lite::hir` | 11,732 | — |
| `vis_core::services` | 4,564 | — |
| `serde_json::ser` | 6,628 | — |
| `vis_store_sqlite::agents` | 11,540 | — |
| `ring::ec` | 11,452 | — |
| `alloc::sync` | 11,360 | — |
| `ruzstd::fse` | 4,684 | — |
| `vis_guest_native::package` | 11,148 | — |
| `vis_events::stream` | 6,468 | — |
| `aho_corasick::automaton` | 11,044 | — |
| `vis_tools::search` | 11,012 | — |
| `vis_guest::python` | 10,844 | — |
| `vis_core::routes::providers` | 3,156 | — |
| `alloc::boxed` | 6,760 | — |
| `vis_codec::wire` | 5,336 | — |
| `vis_core::devices` | 2,140 | — |
| `vis_providers::canonical` | 9,528 | — |
| `vis_core::routes::bash` | 3,488 | — |
| `tokio::sync` | 9,436 | — |
| `vis_providers::catalog` | 9,292 | — |
| `yaml_rust::scanner` | 8,972 | — |
| `vis_jail_native::macos` | 8,812 | — |
| `hashbrown::map` | 3,196 | — |
| `serde::private` | 8,512 | — |
| `serde_json::read` | 3,692 | — |
| `vis_store_sqlite::aggregates` | 8,348 | — |
| `serde_json::number` | 2,048 | — |
| `serde_json::lexical` | 7,960 | — |
| `std::fs` | 7,960 | — |
| `ring::aead` | 7,936 | — |
| `aho_corasick::util` | 7,844 | — |
| `vis_store_sqlite::attachments` | 7,840 | — |
| `std::thread` | 6,104 | — |
| `alloc::io` | 6,000 | — |
| `vis_core::routes::turns` | 3,312 | — |
| `core::result` | 5,372 | — |
| `core::pin` | 6,788 | — |
| `vis_store_sqlite::iterations` | 7,172 | — |
| `sha2::sha256` | 1,948 | — |
| `ring::rsa` | 7,140 | — |
| `core::unicode` | 3,180 | — |
| `vis_providers_native::client` | 7,088 | — |
| `vis_cli::parse_command` | 7,072 | — |
| `vis_providers::error` | 6,988 | — |
| `vis_core::views::operator` | 3,068 | — |
| `vis_core::routes::models` | 2,416 | — |
| `serde_json::error` | 3,296 | — |
| `vis_core::routes::tasks` | 2,464 | — |
| `rustls::enums` | 6,704 | — |
| `rustls::error` | 6,328 | — |
| `base64::engine` | 6,248 | — |
| `vis_tools_native::macos` | 6,160 | — |
| `vis_guest_native::peer` | 6,128 | — |
| `core::net` | 6,116 | — |
| `vis_core::coding` | 2,584 | — |
| `alloc::str` | 2,616 | — |
| `tokio_rustls::common` | 5,632 | — |
| `vis_cli::help` | 5,596 | — |
| `vis_core::routes::state` | 2,052 | — |
| `vis_store_sqlite::council` | 5,520 | — |
| `vis_providers_native::NativeHttp` | 5,432 | — |
| `webpki::end_entity` | 5,424 | — |
| `aho_corasick::dfa` | 5,412 | — |
| `vis_config::patterns` | 2,284 | — |
| `indexmap::inner` | 2,148 | — |
| `regex_automata::dfa` | 5,364 | — |
| `std::hash` | 2,568 | — |
| `vis_codec::compression` | 3,664 | — |
| `vis_core::routes::manual` | 2,024 | — |
| `addr2line::function` | 5,112 | — |
| `vis_providers::auth` | 5,072 | — |
| `ruzstd::bit_io` | 2,032 | — |
| `vis_model::fleet` | 5,036 | — |
| `vis_codec::sse` | 1,544 | — |
| `vis_tools::listing` | 4,844 | — |
| `ruzstd::huff0` | 488 | — |
| `vis_gateway::policy_settings` | 4,684 | — |
| `vis_core::views::Reader` | 1,508 | — |
| `vis_core::routes::tickets` | 1,736 | — |
| `vis_micro::main` | 4,472 | — |
| `vis_core::protocol` | 1,060 | — |
| `rusqlite::error` | 4,400 | — |
| `http::uri` | 4,384 | — |
| `tokio::net` | 4,376 | — |
| `vis_config::yaml` | 4,352 | — |
| `vis_store_sqlite::turns` | 4,260 | — |
| `vis_core::leases` | 3,208 | — |
| `vis_core::views::Entry` | 1,076 | — |
| `tokio::task` | 4,076 | — |
| `vis_events::replay` | 1,688 | — |
| `digest::core_api` | 1,652 | — |
| `yaml_rust::yaml` | 3,948 | — |
| `vis_core::routes::common` | 1,420 | — |
| `core::convert` | 3,704 | — |
| `vis_core::routes::administration` | 1,424 | — |
| `serde_core::de` | 1,332 | — |
| `std::panicking` | 2,412 | — |
| `memchr::memmem` | 3,608 | — |
| `vis_engine::reducer` | 3,608 | — |
| `regex_lite::nfa` | 3,600 | — |
| `vis_core::routes::secrets` | 1,228 | — |
| `vis_store_sqlite::payload` | 3,468 | — |
| `std::process` | 3,400 | — |
| `core::panicking` | 2,616 | — |
| `hashbrown::table` | 712 | — |
| `vis_store_sqlite::sessions` | 3,224 | — |
| `vis_jail_native::process` | 3,220 | — |
| `vis_store_sqlite::automation` | 3,192 | — |
| `vis_providers_native::host` | 3,176 | — |
| `vis_engine::transcript` | 3,116 | — |
| `alloc::alloc` | 1,484 | — |
| `vis_events::journal` | 636 | — |
| `rustls_platform_verifier::verification` | 3,004 | — |
| `rustc_demangle::DemangleStyle` | 2,944 | — |
| `rustls_pki_types::server_name` | 2,944 | — |
| `vis_jail_native::abi` | 2,868 | — |
| `vis_gateway::view_store` | 2,836 | — |
| `std::io` | 2,784 | — |
| `core::hash` | 1,292 | — |
| `webpki::error` | 2,744 | — |
| `std::collections` | 2,456 | — |
| `tokio::util` | 2,704 | — |
| `rusqlite::Connection` | 2,672 | — |
| `rusqlite::statement` | 2,660 | — |
| `vis_config::providers` | 500 | — |
| `vis_store_sqlite::snapshot` | 2,580 | — |
| `vis_gateway::stdio` | 2,552 | — |
| `aho_corasick::ahocorasick` | 2,512 | — |
| `vis_providers::router` | 2,504 | — |
| `rusqlite::row` | 2,500 | — |
| `yaml_rust::emitter` | 2,492 | — |
| `rustc_demangle::try_demangle` | 2,460 | — |
| `vis_gateway::evals` | 2,452 | — |
| `rustls::common_state` | 2,436 | — |
| `vis_events::request` | 496 | — |
| `rustls::tls13` | 2,380 | — |
| `rusqlite::inner_connection` | 2,356 | — |
| `core::char` | 748 | — |
| `std::net` | 2,340 | — |
| `ring::arithmetic` | 2,320 | — |
| `hyper_util::client` | 2,304 | — |
| `object::read` | 2,304 | — |
| `vis_codec::etag` | 864 | — |
| `regex_syntax::unicode` | 2,272 | — |
| `tokio::io` | 2,240 | — |
| `vis_gateway::config` | 2,236 | — |
| `core::cmp` | 992 | — |
| `bytes::bytes` | 2,180 | — |
| `bytes::bytes_mut` | 2,152 | — |
| `vis_store_sqlite::navigation` | 2,084 | — |
| `core::time` | 2,072 | — |
| `std::env` | 2,028 | — |
| `regex_lite::pikevm` | 2,024 | — |
| `addr2line::unit` | 2,000 | — |
| `vis_events_native::FileJournal` | 1,980 | — |
| `ring::digest` | 1,976 | — |
| `vis_events_native::blocking` | 1,964 | — |
| `vis_providers_native::wire` | 1,960 | — |
| `tokio::process` | 1,952 | — |
| `globset::glob` | 1,936 | — |
| `vis_tools_native::authority` | 1,900 | — |
| `vis_gateway::site` | 1,884 | — |
| `regex::builders` | 1,868 | — |
| `vis_model::transport` | 1,832 | — |
| `rusqlite::types` | 1,820 | — |
| `core::array` | 320 | — |
| `vis_gateway::sound_settings` | 1,784 | — |
| `hyper::error` | 1,752 | — |
| `vis_gateway::discovery` | 1,744 | — |
| `itoa::Unsigned` | 716 | — |
| `vis_policy::Policy` | 1,712 | — |
| `vis_guest_native::process` | 1,668 | — |
| `vis_core::routes::resources` | 588 | — |
| `vis_providers_native::tls` | 1,664 | — |
| `vis_guest::block` | 1,660 | — |
| `vis_guest_native::artifact` | 1,660 | — |
| `ruzstd::blocks` | 116 | — |
| `vis_tools::page` | 1,596 | — |
| `tokio::time` | 1,592 | — |
| `vis_policy::rules` | 1,580 | — |
| `core::future` | 252 | — |
| `tokio::signal` | 1,496 | — |
| `globset::MultiStrategyBuilder` | 1,476 | — |
| `vis_events_native::markers` | 1,464 | — |
| `httparse::parse_headers_iter_uninit` | 1,436 | — |
| `hyper::common` | 1,424 | — |
| `vis_core::views::Owner` | 1,176 | — |
| `vis_core::views::Signal` | 680 | — |
| `vis_tools::shell_log` | 1,384 | — |
| `ring::io` | 1,372 | — |
| `alloc::ffi` | 1,360 | — |
| `core::mem` | 664 | — |
| `twox_hash::xxhash64` | 400 | — |
| `alloc::fmt` | 708 | — |
| `rustls::conn` | 1,280 | — |
| `vis_guest_native::environment` | 1,280 | — |
| `vis_core::routes::health` | 496 | — |
| `hyper::body` | 1,256 | — |
| `vis_store_sqlite::queue` | 1,256 | — |
| `vis_core::views::readiness` | 424 | — |
| `tokio_rustls::client` | 1,252 | — |
| `vis_gateway::Options` | 1,252 | — |
| `rustls::webpki` | 1,236 | — |
| `vis_core::views::publish_at` | 448 | — |
| `addr2line::line` | 1,200 | — |
| `ring::limb` | 1,188 | — |
| `zmij::to_decimal` | 628 | — |
| `vis_contract::routes::match_path` | 388 | — |
| `http::status` | 1,136 | — |
| `vis_providers_native::ResponseBody` | 1,116 | — |
| `rusqlite::pragma` | 1,112 | — |
| `vis_tools::file` | 1,100 | — |
| `addr2line::lookup` | 1,088 | — |
| `vis_store_sqlite::forks` | 1,048 | — |
| `linked_hash_map::LinkedHashMap` | 1,040 | — |
| `vis_store_sqlite::settings` | 1,040 | — |
| `vis_engine::provider_failure` | 1,008 | — |
| `vis_events::outbound` | 244 | — |
| `ring::hmac` | 964 | — |
| `memchr::memchr` | 956 | — |
| `ipnet::parser` | 944 | — |
| `vis_tools::glob` | 940 | — |
| `vis_core::routes::routing` | 348 | — |
| `rustix::fs` | 920 | — |
| `hyper::ext` | 904 | — |
| `vis_core::evals` | 352 | — |
| `http_body_util::util` | 900 | — |
| `hyper::headers` | 884 | — |
| `memchr::arch` | 880 | — |
| `ahash::fallback_hash` | 860 | — |
| `regex_syntax::utf8` | 856 | — |
| `regex_syntax::error` | 844 | — |
| `webpki::der` | 844 | — |
| `webpki::verify_cert` | 832 | — |
| `rustls::vecbuf` | 820 | — |
| `core::bstr` | 816 | — |
| `httparse::Response` | 804 | — |
| `zmij::Buffer` | 648 | — |
| `vis_jail_native::files` | 796 | — |
| `smallvec::SmallVec` | 792 | — |
| `mio::sys` | 784 | — |
| `compiler_builtins::int` | 780 | — |
| `vis_core::cors` | 360 | — |
| `rusqlite::str_to_cstring` | 756 | — |
| `http::extensions` | 748 | — |
| `vis_core::views::status` | 236 | — |
| `vis_core::views::save` | 272 | — |
| `vis_config::legacy` | 308 | — |
| `http::request` | 704 | — |
| `miniz_oxide::shared` | 636 | — |
| `vis_store_sqlite::Error` | 684 | — |
| `std::time` | 676 | — |
| `addr2line::frame` | 672 | — |
| `hyper::client` | 640 | — |
| `core::ffi` | 620 | — |
| `vis_core::views::validators` | 324 | — |
| `vis_store_sqlite::workspaces` | 596 | — |
| `rustls::hash_hs` | 576 | — |
| `generic_array::GenericArray` | 156 | — |
| `http::method` | 532 | — |
| `alloc::slice` | 324 | — |
| `bytes::buf` | 528 | — |
| `vis_store_sqlite::rows` | 524 | — |
| `rustix::backend` | 512 | — |
| `regex::regex` | 508 | — |
| `vis_events_native::read_open_snapshot` | 500 | — |
| `security_framework::base` | 496 | — |
| `rustls_pki_types::pem` | 488 | — |
| `vis_providers::presets` | 488 | — |
| `vis_tools::python_text` | 484 | — |
| `vis_guest::ReplyBody` | 472 | — |
| `ring::pkcs8` | 468 | — |
| `rusqlite::params` | 468 | — |
| `serde_core::format` | 212 | — |
| `vis_core::views::publish` | 164 | — |
| `httpdate::date` | 452 | — |
| `core::core_arch` | 448 | — |
| `hashlink::linked_hash_map` | 448 | — |
| `core_foundation::string` | 432 | — |
| `percent_encoding::PercentDecode` | 432 | — |
| `ring::hkdf` | 432 | — |
| `std::alloc` | 328 | — |
| `vis_events_native::read_floor` | 432 | — |
| `vis_config::read_generated` | 188 | — |
| `vis_providers_native::routes::flows` | 416 | — |
| `globset::RequiredExtensionStrategy` | 404 | — |
| `vis_store_sqlite::one` | 404 | — |
| `regex_syntax::debug` | 400 | — |
| `bstr::ext_slice` | 396 | — |
| `signal_hook_registry::handler` | 388 | — |
| `vis_events_native::rotate` | 384 | — |
| `std::panic` | 364 | — |
| `vis_core::views::text_chars` | 176 | — |
| `vis_cli::Output` | 356 | — |
| `vis_codec::attachment` | 356 | — |
| `zmij::Pow10SignificandTable` | 124 | — |
| `rustls::tls12` | 352 | — |
| `vis_core::secret_eq` | 144 | — |
| `vis_gateway::runtime_dir` | 336 | — |
| `itoa::private` | 120 | — |
| `mio::net` | 332 | — |
| `globset::ErrorKind` | 320 | — |
| `rustls::x509` | 312 | — |
| `signal_hook_registry::vec_map` | 308 | — |
| `rustls_pki_types::CertificateDer` | 304 | — |
| `vis_providers_native::routes::definition_key` | 300 | — |
| `serde_core::ser` | 116 | — |
| `httparse::parse_version` | 288 | — |
| `rustc_demangle::SizeLimitedFmtAdapter` | 288 | — |
| `alloc::borrow` | 220 | — |
| `vis_store_sqlite::usage` | 284 | — |
| `hyper::upgrade` | 280 | — |
| `vis_contract::routes::Method` | 140 | — |
| `rustls::record_layer` | 276 | — |
| `untrusted::reader` | 276 | — |
| `security_framework::certificate` | 268 | — |
| `std::os` | 268 | — |
| `libsqlite3_sys::error` | 252 | — |
| `vis_store_sqlite::column_error` | 252 | — |
| `vis_store_sqlite::json_col` | 252 | — |
| `tokio::loom` | 248 | — |
| `vis_store_sqlite::activity` | 244 | — |
| `vis_store_sqlite::blob_json` | 232 | — |
| `vis_store_sqlite::search` | 232 | — |
| `atomic_waker::AtomicWaker` | 228 | — |
| `vis_store_sqlite::blob_text` | 224 | — |
| `vis_core::views::Offline` | 88 | — |
| `vis_core::views::id` | 68 | — |
| `vis_store_sqlite::new_id` | 216 | — |
| `webpki::ring_algs` | 216 | — |
| `getrandom::fill` | 212 | — |
| `ring::polyfill` | 212 | — |
| `tokio::future` | 200 | — |
| `vis_contract::routes::Params` | 72 | — |
| `vis_gateway::build_id` | 200 | — |
| `vis_policy::subset` | 200 | — |
| `base64::write` | 192 | — |
| `httparse::simd` | 188 | — |
| `vis_providers_native::routes::unknown_status` | 188 | — |
| `hashbrown::control` | 40 | — |
| `rustc::__rust_realloc` | 160 | — |
| `rusqlite::transaction` | 176 | — |
| `httparse::Header` | 168 | — |
| `rusqlite::raw_statement` | 168 | — |
| `rustls::verify` | 168 | — |
| `signal_hook_registry::register` | 168 | — |
| `rustc::__rust_alloc_zeroed` | 152 | — |
| `rustls::check` | 164 | — |
| `std::ffi` | 112 | — |
| `core_foundation::array` | 160 | — |
| `httparse::Error` | 160 | — |
| `core::ascii` | 156 | — |
| `rustls::compress` | 156 | — |
| `vis_tools::integer` | 152 | — |
| `rustc::rust_begin_unwind` | 92 | — |
| `rustls_pki_types::alg_id` | 148 | — |
| `want::Taker` | 148 | — |
| `vis_cli::invalid` | 144 | — |
| `memchr::cow` | 140 | — |
| `globset::LiteralStrategy` | 136 | — |
| `rustls_pki_types::base64` | 136 | — |
| `vis_events_native::session_base` | 136 | — |
| `vis_tools::PathGrant` | 136 | — |
| `vis_tools_native::shell` | 136 | — |
| `rustix::timespec` | 132 | — |
| `vis_cli::option_shape` | 132 | — |
| `vis_providers_native::CancelBody` | 132 | — |
| `zmij::umul192_hi128` | 24 | — |
| `core::any` | 96 | — |
| `httparse::skip_empty_lines` | 124 | — |
| `vis_events_native::record_lock` | 124 | — |
| `http::version` | 120 | — |
| `regex_syntax::try_is_word_character` | 120 | — |
| `core_foundation::error` | 112 | — |
| `percent_encoding::after_percent_sign` | 112 | — |
| `rustls::time_provider` | 112 | — |
| `subtle::ConstantTimeEq` | 108 | — |
| `core::alloc` | 100 | — |
| `ring::rand` | 100 | — |
| `vis_tools::Error` | 100 | — |
| `core::panic` | 96 | — |
| `hashbrown::Equivalent` | 52 | — |
| `std::rt` | 96 | — |
| `vis_guest::codec` | 96 | — |
| `vis_policy::covered` | 96 | — |
| `vis_policy::extend_unique` | 96 | — |
| `rustc::__rust_alloc` | 80 | — |
| `getrandom::getrandom` | 92 | — |
| `regex_syntax::escape_into` | 92 | — |
| `smallvec::CollectionAllocErr` | 92 | — |
| `rusqlite::path_to_cstring` | 88 | — |
| `vis_gateway::nonblank` | 84 | — |
| `zeroize::Zeroize` | 84 | — |
| `globset::fnv` | 80 | — |
| `rustls::lock` | 80 | — |
| `rusqlite::errmsg_to_string` | 76 | — |
| `rustls::limited_cache` | 76 | — |
| `vis_providers_native::routes::unknown` | 76 | — |
| `base64::encode` | 72 | — |
| `ignore::pathutil` | 72 | — |
| `linked_hash_map::IntoIter` | 72 | — |
| `core::task` | 68 | — |
| `mio::event` | 68 | — |
| `regex_lite::string` | 68 | — |
| `vis_cli::Arguments` | 68 | — |
| `vis_cli::help_flag` | 68 | — |
| `vis_policy::HostPolicy` | 68 | — |
| `vis_store_sqlite::now_ms` | 68 | — |
| `rusqlite::cache` | 64 | — |
| `rustix::weak` | 64 | — |
| `rustc::rust_panic` | 48 | — |
| `bytes::panic_advance` | 60 | — |
| `core_foundation::data` | 60 | — |
| `regex_lite::error` | 60 | — |
| `rustc::__rust_panic_cleanup` | 60 | — |
| `signal_hook_registry::half_lock` | 60 | — |
| `tokio::macros` | 60 | — |
| `indexmap::util` | 36 | — |
| `bytes::abort` | 56 | — |
| `httparse::skip_spaces` | 56 | — |
| `vis_guest::Namespace` | 56 | — |
| `vis_policy::WorkerPolicyRefused` | 56 | — |
| `core_foundation::base` | 52 | — |
| `globset::ExtensionStrategy` | 52 | — |
| `http_body_util::limited` | 52 | — |
| `regex::escape` | 52 | — |
| `regex_syntax::is_meta_character` | 52 | — |
| `rustls_pki_types::UnixTime` | 52 | — |
| `signal_hook_registry::GlobalData` | 52 | — |
| `smallvec::infallible` | 52 | — |
| `vis_events_native::FileStamp` | 52 | — |
| `vis_events_native::next_after` | 52 | — |
| `http::response` | 48 | — |
| `sha2::core_api` | 8 | — |
| `vis_events::fleet` | 48 | — |
| `rustc::__rust_abort` | 44 | — |
| `core::intrinsics` | 32 | — |
| `ring::bits` | 44 | — |
| `ring::signature` | 44 | — |
| `rustls::suites` | 44 | — |
| `vis_providers_native::routes::text` | 44 | — |
| `core::escape` | 40 | — |
| `vis_cli::children` | 40 | — |
| `vis_guest::Reply` | 40 | — |
| `rustc::__rust_alloc_error_handler` | 24 | — |
| `httparse::iter` | 36 | — |
| `vis_cli::GatewayCommand` | 36 | — |
| `vis_cli::LocalCommand` | 36 | — |
| `zmij::to_bcd_4x4` | 36 | — |
| `rustls::key_log` | 28 | — |
| `tokio::trace` | 28 | — |
| `errno::errno` | 24 | — |
| `ring::cpu` | 24 | — |
| `rustc_demangle::SizeLimitExhausted` | 24 | — |
| `vis_providers_native::routes::upstream` | 24 | — |
| `rustc::__rust_start_panic` | 12 | — |
| `ipnet::ipnet` | 20 | — |
| `ring::error` | 20 | — |
| `subtle::black_box` | 20 | — |
| `vis_core::views::ViewRecord` | 20 | — |
| `vis_guest::HostArguments` | 20 | — |
| `http::byte_str` | 4 | — |
| `ignore::gitignore` | 4 | — |
| `rusqlite::functions` | 4 | — |
| `vis_gateway::argument` | 4 | — |

</details>

<details>
<summary>macOS: 40 largest function bodies</summary>

| Bytes | Function |
| ---: | --- |
| 35,724 | `regex_automata::meta::strategy::new` |
| 33,176 | `<vis_providers_native::routes::Routes as vis_core::services::ProviderRoutes>::provider::{closure#0}` |
| 32,408 | `<vis_model::driver::ModelDriver>::run_pick::{closure#0}` |
| 29,668 | `<vis_engine::driver::Driver<vis_gateway::turns::TurnPolicy>>::drive::{closure#0}` |
| 26,072 | `_sqlite3VdbeExec` |
| 18,560 | `_sqlite3Select` |
| 18,520 | `<rustls::msgs::handshake::HandshakeMessagePayload>::read_version` |
| 18,484 | `vis_core::agents::operation::{closure#0}` |
| 18,448 | `_yy_reduce` |
| 18,092 | `<vis_gateway::turns::NativeTurns>::launch::{closure#0}` |
| 18,052 | `vis_tools_native::session::serve` |
| 16,332 | `<vis_gateway::NativeLocal as vis_cli::Local>::execute::{closure#0}::{closure#0}` |
| 15,984 | `vis_core::agents::operation::{closure#0}` |
| 15,212 | `<vis_providers_native::credentials::NativeCredentials>::resolve_entry::{closure#0}` |
| 14,872 | `vis_core::agents::host_call::{closure#0}` |
| 13,592 | `<vis_tools::Tools>::invoke` |
| 13,316 | `<vis_core::views::ViewRegistry>::action::{closure#0}` |
| 13,200 | `<http::header::name::StandardHeader>::from_bytes` |
| 12,688 | `vis_core::routes::automations::handle::{closure#0}` |
| 12,564 | `vis_gateway::client::history::execute` |
| 12,212 | `<vis_core::routes::settings::Resolved>::read::{closure#0}` |
| 11,884 | `vis_core::routes::views::operation::{closure#0}` |
| 11,472 | `<vis_core::automation::driver::Scheduler>::pass::{closure#0}` |
| 11,372 | `vis_core::routes::transcripts::inspect::route::{closure#0}` |
| 11,280 | `vis_gateway::server::build_gateway::{closure#0}` |
| 11,224 | `vis_core::routes::extensions::client_api::{closure#0}` |
| 11,200 | `_sqlite3Pragma` |
| 11,028 | `_sqlite3WhereBegin` |
| 10,776 | `<vis_store_sqlite::connection::SqliteStore>::read::<alloc::collections::btree::map::BTreeMap<alloc::string::String, vis_store_sqlite::sessions::SessionPageFacts>, <vis_store_sqlite::connection::SqliteStore>::session_page_facts::{closure#0}>::{closure#0}` |
| 10,600 | `vis_gateway::client::execute` |
| 10,388 | `<vis_gateway::turns::NativeTurns>::execute::{closure#0}` |
| 10,376 | `<&mut <vis_tools::native::search::NativeSearch>::rules::{closure#0} as core::ops::function::FnMut<(&&str,)>>::call_mut` |
| 9,912 | `<vis_store_sqlite::connection::SqliteStore>::read::<alloc::vec::Vec<vis_store_sqlite::search::SearchSession>, <vis_store_sqlite::connection::SqliteStore>::session_search::{closure#1}>::{closure#0}` |
| 9,624 | `<vis_store_sqlite::connection::SqliteStore>::write::<core::option::Option<alloc::string::String>, <vis_store_sqlite::connection::SqliteStore>::session_fork_at_turn::{closure#0}>::{closure#0}` |
| 9,368 | `vis_tools::search::grep_page` |
| 9,320 | `<ruzstd::encoding::frame_compressor::FrameCompressor<&[u8], &mut alloc::vec::Vec<u8>, ruzstd::encoding::match_generator::MatchGeneratorDriver>>::compress` |
| 9,272 | `<<vis_gateway::store::NativeStore>::call<(alloc::vec::Vec<vis_engine::queue::Turn>, core::option::Option<vis_engine::queue::HoldReason>), <vis_gateway::store::NativeStore>::load_queue::{closure#0}>::{closure#0} as core::ops::function::FnOnce<(&mut vis_gateway::store::Worker,)>>::call_once::{shim:vtable#0}` |
| 9,220 | `std::sys::backtrace::_print_fmt::{closure#1}` |
| 9,112 | `vis_core::routes::sessions::list::{closure#0}` |
| 8,916 | `<vis_guest_native::package::Package>::read_at` |

</details>

macOS IR:

| Copies | IR lines | Function |
| ---: | ---: | --- |
| 42 | 798 | `<alloc::raw_vec::RawVecInner>::with_capacity_in` |
| 39 | 122 | `core::ptr::drop_glue::<alloc::vec::Vec<u8>>` |
| 33 | 501 | `<u8 as <[_]>::to_vec_in::ConvertVec>::to_vec::<alloc::alloc::Global>` |
| 32 | 88 | `core::ptr::drop_glue::<alloc::string::String>` |
| 30 | 725 | `core::ptr::drop_glue::<core::io::error::Error>` |
| 26 | 234 | `<core::ops::range::RangeFrom<usize> as core::slice::index::SliceIndex<[u8]>>::index` |
| 23 | 389 | `<alloc::vec::Vec<u8>>::append_elements` |
| 23 | 191 | `<&str as core::cmp::PartialEq>::eq` |
| 22 | 1,232 | `core::str::validations::next_code_point::<core::slice::iter::Iter<u8>>` |
| 22 | 189 | `<<std::hash::random::RandomState>::new::KEYS::{K#0}::{closure#1} as core::ops::function::FnOnce<(core::option::Option<&mut core::option::Option<core::cell::Cell<(u64, u64)>>>,)>>::call_once` |
| 21 | 145 | `core::ptr::drop_glue::<core::result::Result<(), core::io::error::Error>>` |
| 21 | 126 | `core::ptr::drop_glue::<core::option::Option<alloc::string::String>>` |

### Share the Subagent operation future

| macOS arm64 stable, on `f529eb9` | Before | After | Saved |
| --- | ---: | ---: | ---: |
| `vis-micro` | 6,875,344 | 6,841,936 | 33,408 |

The native guest host and the native HTTP route use one boxed
local future for a Subagent operation. The attribution found two copies of
the operation poll body, 18,484 and 15,984 bytes, in the native executable.
This cut makes no change to the command values or replies.

### Share JSON and error response formatting

| macOS arm64 stable, after the Subagent cut | Before | After | Saved |
| --- | ---: | ---: | ---: |
| `vis-micro` | 6,841,936 | 6,841,936 | 0 |
| `__TEXT` sections, before padding | 6,268,727 | 6,268,643 | 84 |
| `__DATA_CONST` sections, before padding | 402,616 | 402,544 | 72 |

Use the canonical JSON writer out of line. Build error envelopes from Values
and send existing Values to the writer without a second Serde conversion.
Typed responses still use their original serialization. Segment padding
absorbs the measured section savings in this release.

### Rebase on `9e3d656`

| macOS arm64 stable | Main | With size cuts | Saved |
| --- | ---: | ---: | ---: |
| `vis-micro` | 6,942,032 | 6,908,624 | 33,408 |

Main adds guest input, turn drain and checkpoint restore. With this rebase,
`bin/check` passed, with 243 required exchanges. The five loopback provider styles
passed text turns and turns with a jailed tool.

The optional small standard library build on this rebase is 6,042,496 bytes,
866,128 bytes fewer than stable. It also passes the 243 required exchanges
and the five loopback provider styles on macOS arm64. To reproduce it,
install the pinned nightly and its `rust-src` component, then run:

```sh
rustup toolchain install nightly-2026-10-27 --profile minimal --component rust-src
VIS_BUILD_JOBS=2 VIS_RELEASE_STD=small bin/build --release \
    --target aarch64-apple-darwin -p vis-gateway --bin vis-micro --no-default-features
```

Keep stable as the release default. The nightly build still misses the
4,500,000-byte target by 1,542,496 bytes. It also removes Rust panic messages
and has not passed the Linux and Windows release checks. Keep bundled SQLite
and Unicode regex support. The earlier smaller builds with system SQLite
do not verify the supported macOS deployment range.

### Rebase on `586985f`

| macOS arm64 stable | Main | With size cuts | Saved |
| --- | ---: | ---: | ---: |
| `vis-micro` | 7,092,176 | 7,058,736 | 33,440 |

The full native binary is 8,022,128 bytes. The explicit `aarch64-apple-darwin`
release-target micro build is 7,058,640 bytes with release metadata. With
`VIS_VERSION=0.8.8`, the version in the recorded client requests, it passes
all 254 required exchanges and code-signature verification. The stable native executable
is 2,558,736 bytes above its target. The optional small standard library
reduces it by 882,784 bytes to 6,175,952, still 1,675,952 bytes above the
target. It passes the same 254 required exchanges and five loopback provider
styles on macOS arm64. Linux, other macOS targets and Windows keep their
existing limits.

`bin/check` passes 254 required exchanges. The five scripted provider styles
pass text turns and turns with a jailed tool. Linux arm64 Clippy passes for
`vis-core`.

### Rebase on `6bf8698`

| macOS arm64 stable | Main | With size cuts | Saved |
| --- | ---: | ---: | ---: |
| `vis-micro` | 7,092,192 | 7,058,752 | 33,440 |

Main adds Linux and Windows smoke tests, Windows journal locks and a fix
for reads of completed turns. On macOS arm64 the full edition is 8,022,144
bytes. The explicit `aarch64-apple-darwin` release-target micro build is
7,058,656 bytes. It passes code-signature verification and all 254 required
exchanges with the recorded client version.
`bin/check`, the five loopback provider styles and Linux arm64 Clippy for
`vis-core` pass.

### Installed extension and MCP join

The measurements compare stable release builds before and after the slice on
`1b70623`. The native increase is 100,096 bytes in each macOS arm64 build.
The installer does not scan or start packages at gateway startup. It runs on
explicit package commands. No dependency was added. The other native limits
are unchanged.

## Fourth size slice: native baseline

The `974647b` baseline is 7,192,192 stripped bytes for `vis-micro` and
8,155,568 bytes for `vis` on macOS arm64 with Rust 1.100.1. Use the same
commands as the third slice for the unstripped micro build and the matching
bundled SQLite archive. `bin/size-report` assigns
5,268,636 bytes of Mach-O text, including alignment, to symbol families.
The two constant sections have 1,477,100 bytes; string literals have another
122,863 bytes. The table does not assign those data bytes to crates.
The compiler can inline code from one crate into a symbol from another
crate. These figures are not independent link savings.

| Largest function family | Text bytes |
| --- | ---: |
| SQLite / FTS and API | 648,396 |
| C, shim or unknown | 313,884 |
| `core::slice` | 261,752 |
| `alloc::collections` | 194,000 |
| `vis_gateway::store` | 185,948 |
| `core::ptr` | 167,876 |
| `vis_store_sqlite::connection` | 141,036 |
| `core::iter` | 113,428 |
| `std::sys` | 93,124 |
| `vis_gateway::host` | 87,368 |

| Crate or text owner | Text bytes |
| --- | ---: |
| `core` | 704,236 |
| SQLite C | 648,396 |
| `vis_core` | 638,332 |
| `vis_gateway` | 500,284 |
| C, shim or unknown | 313,884 |
| `alloc` | 294,516 |
| `vis_store_sqlite` | 208,532 |
| `std` | 177,124 |
| `regex_automata` | 137,804 |
| `rustls` | 131,108 |
| `serde_json` | 120,400 |
| `tokio` | 114,768 |
| `vis_tools` | 105,208 |
| `vis_providers` | 98,104 |
| `vis_providers_native` | 91,448 |
| `ring` | 87,600 |
| `vis_guest_native` | 68,240 |
| `vis_engine` | 68,232 |
| `regex_syntax` | 60,592 |
| `aho_corasick` | 56,412 |
| Other named owners | 643,416 |


### Native cuts and probes

The sort symbols contain 255,580 text bytes in 825 spans. The store dispatch
family has 124,240 bytes in 197 spans whose names contain `NativeStore::call`.
The store read and write wrappers have 126,620 bytes in 117 spans. Much of
that code is the body of the operation, not the wrapper itself. Share the
common traversal before changing a query or a record format.

| Cut or probe on `974647b` | `vis-micro` | Bytes saved | Risk and decision |
| --- | ---: | ---: | --- |
| Omit SQLite deserialize, get-table, complete and declared-type API | 7,192,128 | 64 | Not kept. The change removes diagnostic APIs for no useful file size gain. |
| Share SQLite row traversal by parameter shape | 7,159,024 | 33,168 | Kept. Dispatch the row mapper through a borrowed callback. Bind parameters as before, keep statement caching for lists, and stop at the first conversion error. |

Do not omit incremental blob APIs: the SQLite amalgamation uses them inside
FTS5 and the native link fails without them. Its generated parser still
references the ALTER TABLE functions, so do not apply `SQLITE_OMIT_ALTERTABLE`
to that amalgamation. Keep the planner options, FTS5, JSON, triggers, WAL, and
foreign keys.


### Rebase on `1b70623`

The macOS arm64 baseline with live voice is 7,192,192 bytes for `vis-micro`
and 8,289,072 bytes for `vis`. All figures below are stable release builds.

| Probe with shared row traversal | `vis-micro` | Decision |
| --- | ---: | --- |
| Sort indexes for five stable search and aggregate sorts | 7,158,992 | Not kept. The small change in file size does not pay for the extra buffer and record moves. |
| Share each native store reply future by result type | 7,158,960 | Not kept. The extra call boundary makes no useful change in file size. |

The micro graph in these probes has one Rustls crypto provider (ring)
and no HTTP/2. Keep TLS 1.2 and 1.3 and the platform certificate verifier.
A platform TLS transport needs release and proxy checks on each platform.
The local CLI still uses the Hyper HTTP/1 client. Joining it to the provider
transport needs the same header and body limits, read deadlines and event
stream behavior. Both transports use the existing Tokio runtime features.

The duplicate dependencies in this graph are `base64` (tool and provider
payloads versus proxy authentication), `getrandom` (ring, gateway, provider
host) and `hashbrown` (SQLite statement cache versus ordered JSON). The
working release already has fat LTO, one codegen unit, `opt-level = "z"`,
stripped symbols and panic abort. Keep the Unicode regex behavior for tool
search and the separate policy regex behavior. Keep the shared JSON decoder
that gives a value to each route that needs a JSON body.

The local nightly toolchain could not run `rustc -vV`: its manifest is
missing. There is no new measurement of `VIS_RELEASE_STD=small`. It stays
optional: immediate abort loses the panic message, Rust backtrace and
panic hook, and the release matrix has not verified it. The earlier
measurements of this option still miss 4,500,000 bytes. The target needs a
larger change than the retained traversal or these probes. The host
`vis_micro` limit is lower by the measured 33,168 bytes. It keeps the same
space for unrelated changes. No other release target limit changes. Moving SQLite
into the operating system would move bytes out of the executable, but
would not establish the deployment floor or keep one SQLite feature set.


### Stable builds with shared row traversal

| macOS arm64 base | Edition | Main | With cut | Saved |
| --- | --- | ---: | ---: | ---: |
| `1b70623` | `vis-micro` | 7,192,192 | 7,159,024 | 33,168 |
| `1b70623` | `vis` | 8,289,072 | 8,272,400 | 16,672 |
| `69f6db7` | `vis-micro` | 7,242,176 | 7,208,992 | 33,184 |
| `69f6db7` | `vis` | 8,372,128 | 8,338,944 | 33,184 |

The `69f6db7` main figures are from the provider worktree's stable release
artifacts. The cut figures are from this slice. `vis-micro` still needs a
reduction of 2,708,992 bytes to reach 4,500,000.

`bin/check` passed on both rebases, with 254 required exchanges. The five loopback provider styles each passed a text turn
and a turn with a jailed tool. No release target outside macOS arm64 was
measured in this slice.

### Native turn and SDK replay

| Feature on `e58d15a`, stable macOS arm64 | Host `vis-micro` bytes | Change |
| --- | ---: | ---: |
| Main with Council and Subagents | 7,342,384 | — |
| Native prompt and history, saved goals and request usage, guest format, and leased Bash and Files | 7,425,824 | +83,440 |
| Locked runtime stage and required HTTP replay tests | — | 0 (test harness only) |

The native row is a joint measurement. Link-time optimization shares code
across these features, so the row does not claim per-feature additive sizes.
Bash, Files and the Council host share one session policy. The picker and
session policy share a file-grant constructor. No dependency was added.
The explicit `aarch64-apple-darwin` target measures 7,425,712 bytes.
The two macOS arm64 limits use the measured bytes plus 1%, rounded up.
Other native limits are unchanged.

### Installed extension tools and MCP sessions

These are stable stripped macOS arm64 builds. The base is `d871481`.

| Stage | `vis-micro` | `vis` |
| --- | ---: | ---: |
| Base | 7,342,352 | — |
| Approved extension tools, MCP authorization and session close | 7,375,712 | 8,489,120 |

The 33,360 added micro bytes include the approved snapshot copy and worker
binding, MCP OAuth discovery and client registration, and HTTP session close.
The changes add no dependencies.

On `356d436`, the base includes native turn and SDK replay. Compare the
stripped macOS arm64 builds from that base and from this rebase:

| Output | Base | With this slice | Change |
| --- | ---: | ---: | ---: |
| `vis-micro` | 7,425,824 | 7,492,192 | +66,368 |
| `vis` | 8,555,728 | 8,589,072 | +33,344 |

These are joint measurements, not additive costs of individual features.
The host `vis-micro` limit remains 7,500,083 bytes. No size limit changes on this rebase.

### Mobile push, automation, and guest files

These are stable stripped macOS arm64 builds.

| Source | `vis-micro` |
| --- | ---: |
| Task base `974647b` | 7,192,192 |
| Slice on `8a32d1d` | 7,508,800 |
| Slice on `d871481` | 7,525,552 |

The last two rows also include changes in main after the task base. On
`d871481`, the native binary is 160,341 bytes above the 7,365,211-byte
limit. The full edition is
8,638,848 bytes. No size limit changed in this slice.

| Native build on the `1b70623` base | `vis-micro` | Change (bytes) |
| --- | ---: | ---: |
| Base | 7,192,192 | — |
| Mobile push, relay alerts, and automation recovery | 7,358,656 | +166,464 |
| Picker and SDK writes, guest attachments, and replay fixes | 7,375,328 | +16,672 |
| Shared JWT and bounded response code; boxed push futures | 7,375,344 | +16 |
| Probe: omit direct APNs send; keep APNs status | 7,242,384 | −132,960 |
| Probe: also omit direct FCM send; keep FCM status | 7,242,320 | −64 |

The last two rows remove only sender calls, one at a time, from a copy of
the preceding build. They measure linked file sizes, not the size of one crate or
function. The APNs probe removes its HTTP/2 path. The FCM result is the
net file change after APNs removal. Neither probe build is shipped.

#### Bounded direct mobile push

| Stripped macOS arm64 build | `vis-micro` | Change |
| --- | ---: | ---: |
| On `d871481`: direct APNs with `h2` | 7,525,552 | — |
| On `d871481`: bounded APNs client, picker links and activation seams | 7,425,728 | −99,824 |
| Probe: omit direct APNs send; keep APNs status | 7,392,576 | −33,152 from the bounded build |
| Probe: omit FCM RSA key parsing and signing only | 7,425,712 | −16 from the bounded build |

Direct APNs measured 132,960 bytes with `h2` and 33,152 bytes with the
bounded client, a reduction of 99,808 bytes across the two sender probes.
The full replacement drops `h2` and `tokio-util`. It reuses the native HTTP
transport's rustls handshake and certificate verifier, with ALPN `h2`. APNs
and VAPID use the same ES256 signer. There is no second TLS stack or ES256
implementation.

FCM uses ring's PKCS#8 RSA key parser and PKCS#1 v1.5 SHA-256 signer. Ring
is already in the transport graph. The FCM probe keeps the OAuth and send
paths and changes only the private-key operations. It measures the change
in the stripped file after link and section alignment, not the RSA code
span. Only the normal builds run the loopback tests or ship.

#### Rebase on `356d436`

| macOS arm64 stable | `vis-micro` | Limit |
| --- | ---: | ---: |
| Host | 7,492,496 | 7,567,421 |
| Explicit `aarch64-apple-darwin` release target | 7,492,352 | 7,567,276 |

The combined change adds 66,672 bytes to the host build on `356d436`.
The two limits are the measured release sizes plus 1%, rounded up. Other
platform limits are unchanged.

### Cold data on `8a32d1d` (macOS arm64)

The stripped micro build is 7,325,632 bytes. Its unstripped copy has
1,068,684 bytes in `__TEXT,__const`, 422,000 in `__DATA_CONST,__const`
and 123,767 in `__TEXT,__cstring`. The linker can omit names and merge
constants. A span from `bin/size-report --macho-constants` is not the size
of the named constant. For example, the 289,552-byte span that starts at
the Rustls HelloRetryRequest random contains much more than that 32-byte value.

| Asset | Plain or source bytes | Micro bytes before the cut | Notes |
| --- | ---: | ---: | --- |
| OpenAPI | 889,281 | 142,741 | One gzip copy, no separate plain copy. |
| SQLite schema | 70,567 | 16,149 | One raw DEFLATE copy. |
| View rules | 62,552 | 8,147 | Gzip projection of the 261,243-byte View schema. |
| Settings schema and built-ins | 20,169 + 8,545 | 3,750 + 1,957 | Separate gzip projections. |
| Absent-port voice catalog | 5,293 | 1,329 | Gzip projection. |
| Gateway and Voice schemas | 652,688 + 15,682 | No separate copies | Generation inputs. The complete files are not in micro. |
| Engine prompt fragments | 98–1,704 each | Each linked fragment is less than 4 KiB | They are not one embedded manual or catalog. |
| Manual | Variable | 0 | Separate `vis-docs` files in release bundles that stage it. |
| Speech and Decisions manifests, model licenses | 38,834 + 21,942 + 33,404 | 0 | Full edition only. |

These are also linked in the arm64 micro build:

- The ring P-256 precomputation is 151,552 bytes (37 rows of 64 points,
  64 bytes per point). The curve25519 table is 24,576 bytes.
- The SQLite parser's lookahead and action tables have 4,656 and 4,284
  bytes respectively. FTS5 has two 3,530-byte Unicode arrays.
- Exact byte searches for the Unicode range arrays from `regex-syntax`
  find 219,264 distinct bytes after shared ranges are counted once. The
  simple case-fold table has 2,938 rows of 24 bytes (70,512 bytes), plus
  the data it points to. These figures do not count names or pointer
  tables. Ranges over 4 KiB, in bytes:

| Regex table | Range and byte count |
| --- | --- |
| General category | Letter 5,416; Lowercase Letter 5,296; Other 5,888; Other Letter 4,224; Unassigned 5,848; Uppercase Letter 5,208 |
| Perl word | Word 6,368 |
| Boolean property | Alphabetic 6,056; Changes When Casefolded 5,008; Changes When Lowercased 4,912; Changes When Titlecased 5,032; Changes When Uppercased 5,040; Grapheme Base 7,152; ID Continue 6,344; ID Start 5,416; Lowercase 5,400; Uppercase 5,248; XID Continue 6,400; XID Start 5,472 |
| Sentence break | Lower 5,384; OLetter 4,488; Upper 5,256 |
| Word break | ALetter 4,760 |

The normal micro graph has no IDNA or ICU data provider, `encoding_rs`,
or `webpki-roots`. `rustls-webpki` is the verifier code, not a bundled root
list. The Rust standard library also has float-conversion and Unicode tables.
Their section spans are not included in the exact Unicode range sum above.

Native OpenAPI now stores one 112,651-byte zstd frame. The first request
that needs the body decodes it; the first gzip response also generates
the original gzip bytes. Neither operation runs for a matching ETag.
The generator still writes the byte-exact gzip sidecar for the HTTP replay coverage tool.
The resulting native `vis-micro` is 7,292,624 bytes, a gain of 33,008.
Both macOS arm64 limits are already below that measurement plus 1%.

### Unicode search and globs

`vis-tools` calls `regex-automata` directly with the same UTF-8, Unicode,
match and size bounds as the `regex` wrapper. `regex-syntax` supplies
glob escaping. Both packages were already linked. The native micro size
is 7,276,000 bytes, down 16,624 from the OpenAPI cut. The macOS arm64
limits are 7,348,760 bytes (measured size plus 1%). Tests cover Unicode
properties, word boundaries, case folding, character sets, invalid
patterns and recursive globs. All 254 required exchanges pass.

`regex-lite` does not implement these Unicode properties, folds or
boundaries. The Unix ignore reader also links `regex-automata`,
`regex-syntax` and `aho-corasick` through `ignore` and `globset`.
The schema validator uses the `regex` wrapper in tests. `vis-policy`
uses `regex-lite` for its generated patterns. Removing the Unicode engine
would change file and search results.

### Small standard library on macOS arm64

The same `nightly-2026-10-27` pin works with a fresh manifest and
`rust-src` (rustc `16d1ffac1`). `bin/build` checks for both before a
small build. `bin/check` can now check the opt-in release without
overwriting the stable native executables.

| Release standard library | `vis-micro` | Change from stable | Rust panic output |
| --- | ---: | ---: | --- |
| Stable | 7,276,000 | — | Normal stable panic diagnostics |
| Nightly, immediate abort | 6,376,560 | -899,440 | No message, source location, hook or backtrace |
| Nightly, abort with `-Zlocation-detail=file,line` | 6,760,736 | -515,264 | Message, file and line, hook; no backtrace feature |

Both nightly builds use `build-std=std,panic_abort` with only
`optimize_for_size` from the default-optional standard library features.
Both pass 254 required exchanges and the loopback Chat text and jailed
tool turns. Keeping diagnostics adds 384,176 bytes over immediate abort,
so this slice does not add another production profile. The smaller build
still needs 1,876,560 bytes to reach the target. Stable stays the release
default; the nightly build and execution checks are not complete for
macOS Intel, Linux arm64, Linux x86-64 or Windows x86-64.

### SQLite, code generation, and TLS probes

The working macOS arm64 profile uses `z`, fat LTO, one codegen unit,
stripped symbols and abort on panic. The bundled SQLite build uses `-Oz`
with Clang, `-Os` with GCC and `/O1` with MSVC. It keeps FTS5, incremental
BLOB support, JSON, WAL, triggers, window functions and thread safety.

| SQLite C probe | Object section bytes | Change from `-Oz` |
| --- | ---: | ---: |
| Current flags, `-Oz` | 832,237 | — |
| Current flags, `-Os` | 900,922 | +68,685 |
| `OMIT_AUTHORIZATION` only | 828,517 | -3,720 |
| `OMIT_INTROSPECTION_PRAGMAS` only | 831,490 | -747 |
| `OMIT_GET_TABLE` only | 831,207 | -1,030 |
| Without `ENABLE_STAT4` | 821,621 | -10,616 |
| All three extra `OMIT` flags | 826,856 | -5,381 |

These are C object section totals before linker dead stripping. At the
executable level, applying `-Os` only to SQLite raises micro from
7,276,000 to 7,405,984 bytes (+129,984). Omitting the authorizer and
introspection pragmas together yields 7,275,968 bytes (-32). This does
not justify removing those interfaces. `sqlite3_get_table` is not used.
Keep STAT4 to preserve the planner for existing databases.

Setting only `vis-store-sqlite`, `vis-events-native` and
`vis-providers-native` to optimization level `2` gives 7,851,744 bytes
(+575,744). Cold crates stay at `z` in the probe. No sustained throughput
result supports this higher size. The production profile does not change.

The macOS Secure Transport probe accepts a TLS 1.2 minimum and rejects
a TLS 1.3 minimum with `-9830`. This is the `native-tls` macOS backend.
The 33,640-byte probe calls the system API only; it is not a gateway size
comparison. Network.framework has TLS 1.3, but its connection API is not
a drop-in replacement for the existing TLS layer over a connected async
stream. That layer also wraps a proxy tunnel and a socket connected to a
checked address. Schannel was not measured or run on Windows. The native
default already uses only the ring crypto provider with the platform
verifier and no bundled WebPKI roots. Web Push still needs ring's P-256
code and table even if the provider transport changes.

The two retained stable cuts on `8a32d1d` save 49,632 bytes combined.
The stable binary still needs 2,776,000 bytes to reach 4,500,000. First
verify the small standard library on the release matrix. Then measure
shared native store and route dispatch bodies, and a compact Unicode data
representation that keeps property and folding results. Count full
package bytes as well as executable bytes if shared libraries are moved
out of the image.

### Verified stable rebase on `e58d15a`

| Release artifact | Main | With this slice | Change |
| --- | ---: | ---: | ---: |
| macOS arm64 `vis-micro` | 7,342,384 | 7,292,768 | -49,616 |

The full native edition is 8,422,800 bytes. Both native arm64 limits
remain 7,348,760 bytes, less than the measured size plus 1%. Stable
`vis-micro` still needs 2,792,768 bytes to reach the target.

The stable `bin/check` passes, with 254 required exchanges. The loopback Chat text and jailed tool turns pass.
Clippy also passes for `vis-core` and `vis-tools` on the arm64 Linux
target; no Linux executable was run.

On the same rebase, `VIS_RELEASE_STD=small bin/check` passes, including
all required exchanges. The loopback Chat
text and jailed tool turns also pass. The small build is 6,393,296 bytes
for micro and 7,439,824 for full.
This validates the optional build on macOS arm64, not the release matrix.

### Stable release on `8b10c22`

| Release artifact | Main | With this slice | Change |
| --- | ---: | ---: | ---: |
| macOS arm64 host `vis-micro` | 7,542,352 | 7,492,720 | -49,632 |
| Explicit `aarch64-apple-darwin` `vis-micro` | 7,525,728 | 7,492,608 | -33,120 |
| macOS arm64 host `vis` | 8,639,200 | 8,606,208 | -32,992 |

The native baseline was built on `ab4943e`.

The measured native sizes plus 1%, rounded up, are 7,567,648 bytes for the
host and 7,567,535 bytes for the explicit target. The current native limits
of 7,567,421 and 7,567,276 bytes are already tighter. The stable host micro build still needs a reduction
of 2,992,720 bytes to reach 4,500,000.

`VIS_BUILD_JOBS=2 bin/check` passes, with 310 required native exchanges. The loopback
Chat text and jailed tool turns pass. Clippy passes for `vis-core` and
`vis-tools` on the arm64 Linux target. No Linux executable was run. The
optional small standard library was last checked on `e58d15a` and is not
the release default.

### Extension and MCP host services on `53e51699`

| Release artifact | Main | With this slice | Change |
| --- | ---: | ---: | ---: |
| macOS arm64 host `vis-micro` | 7,509,440 | 7,575,952 | +66,512 |

The native join adds reviewed file grants, installed extension state,
attachments, Views, package receipts, and MCP OAuth and task handling.
Source and prepared artifacts use the same copy checks. Both MCP HTTP
protocols use the same catalog reader. These changes add no dependency.

Set the two macOS arm64 limits to the measured host size plus 1%, rounded
up (7,651,712 bytes). The explicit target was not rebuilt. Keep the other
native limits unchanged.

### Native features on `731c0340`

| Stable release artifact | Original `ab4943e` | Combined | Change |
| --- | ---: | ---: | ---: |
| macOS arm64 host `vis-micro` | 7,542,352 | 7,575,984 | +33,632 |
| Explicit `aarch64-apple-darwin` `vis-micro` | 7,525,728 | 7,575,856 | +50,128 |
| macOS arm64 host `vis` | 8,639,200 | 8,706,352 | +67,152 |

The combined measurements include the provider and voice updates. On the same earlier base (`53e51699`), this feature slice
adds 49,936 bytes to host `vis-micro` (7,509,440 to 7,559,376) and 49,920
bytes to `vis` (8,622,896 to 8,672,816).

The native cost comes from the prompt and context inspectors, shared
transcript and usage code, and the Bash and event joins. The slice shares
the runtime prompt text and removes compiled Unicode tables. The exact
prompt tokenizer reads two verified release assets: 3,613,922 bytes for
the vocabulary and 25,384 bytes for the Unicode categories. Neither asset
is in the native executable. There is no new
crate dependency.

Set only the macOS arm64 micro limits to the measured sizes plus 1%,
rounded up: 7,651,744 bytes for the host and 7,651,615 for the explicit
target.

### Provider continuity on `0cf5080d`

| Stable release artifact | Main | With this slice | Change |
| --- | ---: | ---: | ---: |
| macOS arm64 host `vis-micro` | 7,642,736 | 7,725,984 | +83,248 |
| Explicit `aarch64-apple-darwin` `vis-micro` | 7,642,624 | 7,725,872 | +83,248 |
| macOS arm64 host `vis` | 8,939,776 | 9,006,480 | +66,704 |

The stable host builds also measure the feature groups on `c72abf8c`:

| Added feature group | Host `vis-micro` bytes | Change |
| --- | ---: | ---: |
| Main before this slice | 7,626,016 | — |
| Reuse the provider prefix after a completed turn and a restart | 7,659,248 | +33,232 |
| Threads, refusal accounting, watchdog reasons, approved project providers, and reasoning summaries | 7,709,248 | +50,000 |
| Save generated images, meter Codex tiers, and share the encoding paths | 7,709,280 | +32 |

The last row shares the text and tool JSON between Messages requests and
saved cache rows. It also shares project definition parsing, the callback
argument envelope, and timeout formatting. These cuts do not change the
stripped file size on `c72abf8c`. The rows measure groups because the linker
can use the same executable page for code from different features. No crate
dependency or embedded model catalog is added.

Set only the macOS arm64 micro limits to the measured sizes plus 1%, rounded
up: 7,803,244 bytes for the host, and 7,803,131 for the
explicit target. The other native limits do not change.

### Provider continuity after rebase on `baad1d8b`

| Stable release artifact | Main | With this slice | Change |
| --- | ---: | ---: | ---: |
| macOS arm64 host `vis-micro` | 7,692,640 | 7,759,376 | +66,736 |
| Explicit `aarch64-apple-darwin` `vis-micro` | 7,692,528 | 7,759,232 | +66,704 |

Both measured native files are below the limits on this base. Keep the
limits unchanged.

## Small native standard library

On base `cd1174d6`, a small standard library with abort and a one-line
panic log reduces both macOS arm64 editions. The standard library pin is
in `rust-toolchain-small`. These builds use the release profile through
`bin/build`, with `aarch64-apple-darwin` as the explicit target.

| Release artifact | Stable baseline | File and line | File only | Change from stable |
| --- | ---: | ---: | ---: | ---: |
| macOS arm64 `vis-micro` | 7,492,608 | 6,977,488 | 6,811,520 | -681,088 |
| macOS arm64 `vis` | 8,606,208 | 8,057,504 | 7,891,792 | -714,416 |

The full stable baseline is the host build from the previous table. The
file-only build logs the panic message and file but does not keep the
line, column, or backtrace. It saves 165,968 more bytes for micro and
165,712 for full than file-and-line diagnostics. Do not compare this to
the older immediate-abort build as if the diagnostics were the same:
immediate abort removed the panic hook.

The file-only micro build matches all 310 required recorded exchanges. It
also passes the loopback Chat text and jailed tool turns with the staged
runtime. Both editions use this build by default when the release packer
selects `aarch64-apple-darwin`. The small micro limit is 6,879,636 bytes
(measured +1%, rounded up). The stable release limits stay in force when
`VIS_RELEASE_STD=stable`.

### Small standard library target checks

Both editions build through `bin/build --release --target` with the same
nightly pin and file-only panic hook. These are executable sizes, not
archive sizes. The tests use base `cd1174d6` plus the small release change.

| Target | `vis-micro` | `vis` | Check |
| --- | ---: | ---: | --- |
| `aarch64-apple-darwin` | 6,811,520 | 7,891,792 | Native HTTP replay and loopback turns for micro |
| `aarch64-unknown-linux-gnu` | 8,540,960 | 9,952,776 | Cross-link with glibc 2.35 sysroot |
| `x86_64-unknown-linux-gnu` | 10,530,144 | 12,191,064 | Cross-link with glibc 2.35 sysroot |
| `aarch64-unknown-linux-musl` | 8,256,136 | 9,506,360 | Static cross-link, build only |
| `x86_64-unknown-linux-musl` | 10,651,408 | 12,327,232 | Static PIE cross-link, build only |
| `x86_64-pc-windows-msvc` | — | — | No MSVC SDK or linker on the test host; keep stable |

The Linux builds use Zig 0.16 for C and its GNU sysroots. Both GNU
architectures need at most glibc 2.34 in the linked image. The arm64 GNU
link uses the pinned Rust linker to keep the Cortex-A53 erratum fix. The
musl links use the Rust target's self-contained CRT and libc with Clang
and the pinned Rust linker. The musl builds do not verify dynamic loading
for full inference. No Linux executable or non-arm64 archive was run.

Enable small builds by default for macOS arm64 and Linux GNU releases.
The arm64 GNU small micro limit is 8,626,370 bytes (measured +1%, rounded up).
Vis has no Intel Mac release. Keep the existing tighter
10,601,370-byte limit on x86-64 GNU. Keep stable for Windows and
build-only musl targets. Musl stays outside the release packer.

## Native link map before the constant cuts

On `831c79a9` with the small-release changes, the stripped macOS arm64
executables are 6,894,800 bytes (micro) and 7,975,488 bytes (full).
The unstripped micro link map gives byte counts for live linker atoms,
not distances to the next symbol. This table uses that same build. The
build has 44,534 nonempty text atoms and 21,716 nonempty constant atoms.

| Section | Live atom bytes | Other bytes | Section bytes |
| --- | ---: | ---: | ---: |
| `__TEXT,__text` | 5,055,080 | 168 | 5,055,248 |
| `__TEXT,__const` | 1,048,082 | 4,218 | 1,052,300 |
| `__TEXT,__cstring` | 129,348 | 3 | 129,351 |
| `__DATA_CONST,__const` | 297,568 | 0 | 297,568 |
| Constant total | 1,474,998 | 4,221 | 1,479,219 |

| Source or symbol | Linked bytes | How to identify it |
| --- | ---: | --- |
| OpenAPI frame | 112,590 | Match `crates/core/vis-core/src/routes/openapi.gen.json.zst` |
| Provider model catalog | 108,290 | Match `crates/llm/vis-providers/src/models.dev.json` |
| SQLite schema frame | 16,149 | Match the pre-cut `OUT_DIR/schema.deflate` |
| View rule frame | 8,147 | Match the generated View rules gzip |
| Config schema and settings frames | 3,818 + 1,957 | Match the generated config gzip files |
| Fallback voice frame | 1,329 | Match the generated public voice gzip |
| Linked whole prompt strings | 1,704 + 1,246 + 161 | Goal rules, common interactive, and goal continuation. Common CLI is not a whole match. |
| Unicode range arrays | 220,928 | Match Unicode 16.0 range endpoints from `regex-syntax` 0.8.12 as little-endian pairs. Count shared and nested arrays once. |
| Unicode simple folding headers | 70,512 | Resolve all 2,938 key/pointer/count rows and compare the mappings with `case_folding_simple.rs`. This excludes the values. |
| Contract route descriptors | 20,736 | The 288 rows from `routes_gen.rs`, 72 bytes each. All path pointers match the generated routes in order. |
| Ring tables | 151,552 + 24,576 | `ecp_nistz256_precomputed` and `k25519Precomp` |
| SQLite named constants | 64,977 | Atoms from `sqlite3.o`. This excludes the schema frame. |
| Float conversion | 10,416 | Rust `core::num::imp::dec2flt::table::POWER_OF_FIVE_128` |

The linker pools strings and can leave anonymous constants after LTO.
Do not assign those atoms to a source file by size alone. For example,
the constant table has 356,208 printable UTF-8 bytes in `__const` atoms
of at least 12 bytes, including matched JSON and prompts. It has another
84,857 such bytes in `__cstring` atoms. Only 83 bytes of these whole
strings are extra identical copies. Short strings, substrings, pooled
pointers, and alignment are not part of this duplicate count. Sharing
error text across crates only to remove identical literals does not have
a material size benefit here. Keep different wire messages distinct.

To get every constant atom and the largest 200 text atoms on macOS, use
an unstripped link. Use a compiler wrapper that passes the map option:

```sh
mkdir -p target
cat > target/macho-map-cc <<'SH'
#!/bin/sh
exec /usr/bin/cc -Wl,-map,"$VIS_LINK_MAP" "$@"
SH
chmod +x target/macho-map-cc
VIS_LINK_MAP="$PWD/target/vis-micro.map" \
CARGO_TARGET_AARCH64_APPLE_DARWIN_LINKER="$PWD/target/macho-map-cc" \
CARGO_PROFILE_RELEASE_STRIP=none \
  bin/build --release --target aarch64-apple-darwin -p vis-gateway \
  --bin vis-micro --no-default-features
bin/size-link-map target/vis-micro.map target/vis-micro \
  --image target/aarch64-apple-darwin/release/vis-micro \
  --asset crates/core/vis-core/src/routes/openapi.gen.json.zst
head -201 target/vis-micro-text.tsv
```

Pass `--llvm-prefix` if LLVM tools are not in `PATH`. Use more `--asset`
options to find exact payloads inside the matching image. The report
keeps the byte count, section, address, demangled name, object, source
matches, and literal C string text. It keeps one row for aliases with
identical ranges. Code inlined by LTO follows the live atom, not the
original dependency. Use a separate stripped `bin/build` for the file
size and the budget.

### Cold JSON, SQL, and prompt assets

Use the existing Zstandard decoder for the pinned model catalog, generated
View and voice data, config schema and settings data, SQLite schema, and
engine prompt parts. Keep the existing gzip wire codec and OpenAPI
sidecar. Decode the model catalog once on first use and share its immutable
JSON. The SQLite schema and prompt tests compare the expanded bytes with
the source files. The model catalog test does the same for its source JSON.

| Asset | Linked bytes before | Packed bytes |
| --- | ---: | ---: |
| Model catalog | 108,290 | 6,784 |
| Config schema | 3,818 | 3,559 |
| Built-in settings | 1,957 | 1,878 |
| View rules | 8,147 | 7,198 |
| Voice catalog | 1,329 | 1,300 |
| SQLite schema | 16,149 | 15,033 |
| Four engine prompt parts | 3,111 in whole matched atoms | 1,486 |

On the same base and target, the stripped micro executable drops from
6,894,800 to 6,779,040 bytes (-115,760). Set its small release limit to
6,846,831 bytes. The exact-byte asset checks and the engine library tests
pass. The stable limits are not changed by this measurement.

### Use the published regex-syntax package

Vis does not keep a source copy of `regex-syntax`. The workspace uses the
published 0.8.12 package again, with its own Unicode tables. Search syntax
and results do not change.

On macOS arm64 with the stable standard library, the stripped micro
executable is 7,826,544 bytes. The packed tables saved 231,168 bytes on the
small release. Each micro limit goes up by 262,144 bytes. The small limits
were not measured again on this host.

### Dispatch and serialization probes

The 200 largest text atoms in the pre-cut map account for 1,438,556 bytes.
The largest are regex strategy creation (44,896), the engine driver
(31,284), provider routing (30,736), model selection (29,448),
SQLite execution (26,072), and native turn launch (25,096).
Small shared helpers do not change the large state machines and C code.

| Helper before the change | Text atoms | Bytes |
| --- | ---: | ---: |
| SQLite `select_rows` | 11 | 4,036 |
| SQLite `select_one` | 7 | 1,816 |
| Charred `write_value` including inner closures | 6 | 1,668 |
| Charred `write_string` | 2 | 908 |

Each probe uses the same stripped macOS arm64 release on `831c79a9`
with the packed Unicode tables. They share the SQLite stepping code
behind an object-safe parameter binder and use one formatter body for
the Charred JSON and bounded event writers. The SQLite and codec tests
pass, including missing rows, mapping errors and cached statement reuse.

| Probe | Micro bytes | Change from 6,547,872 |
| --- | ---: | ---: |
| Shared SQLite parameter binding | 6,547,808 | -64 |
| Shared JSON writer | 6,547,872 | 0 |
| Both | 6,547,792 | -80 |

Keep the simpler code and the existing limit. The current row readers
already share the decoders' iteration machinery; the parameter shims
return almost all the size saved by the probe. The routes already use
function pointers with a boxed future. The Charred and bounded writers
already share their JSON rules. The typed serde paths for disk and
provider records have different escape, number and field-order rules.
Do not replace them with Charred output. The CLI Hyper connection and
the provider/MCP client keep separate timeout, framing and connection
checks. Measure a shared socket layer before removing either path.


### Integrated size and limits

These macOS arm64 builds use `bin/build`. The before row for `baad1d8b`
uses the stable measurement at the start of this file.
Native sizes are stripped executable bytes, not bundle sizes.

| Build | `vis-micro` | `vis` |
| --- | ---: | ---: |
| Initial `cd1174d6`, stable | 7,492,720 | 8,606,208 |
| `baad1d8b`, before size6, stable | 7,692,640 | 8,973,088 |
| `baad1d8b` with size6, stable | 7,362,272 | 8,659,168 |
| `baad1d8b` with size6, small std | 6,680,848 | 7,894,992 |
| `da79b850` with size6, stable | 7,445,504 | 8,725,888 |
| `da79b850` with size6, small std | 6,747,600 | 7,961,696 |

On `baad1d8b`, the cuts save 330,368 micro bytes and 313,920 full bytes
with the same stable compiler. Selecting small
std saves a further 697,904 micro bytes and 764,192 full bytes on
`da79b850`.

On `da79b850`, stable `bin/check` passes on retry after a loopback model
download test timed out. The small release passes all 310 required
exchanges and the loopback Chat text and jailed tool fixture with its
staged worker. GNU arm64 Clippy passes for `vis-codec`,
`vis-config`, `vis-core`, `vis-engine`, `vis-providers`, and `vis-tools`.
The standalone vendor lint still reports vendor lints under
`-D warnings`; the vendor library tests and no-default build pass.

On `baad1d8b`, the native host limit went from 7,769,567 to 7,435,895
bytes. The small release limit went from 6,613,351 to 6,747,657 bytes.
This base adds runtime descriptors, CLI grant checks, live View checks
and call-owned extension signals to the earlier packed-table build.
These limits use the measured sizes plus 1%, rounded up.

On `da79b850`, the provider continuity changes are also present. The
stable file is 83,232 bytes larger than on `baad1d8b` with size6. Set
`vis_micro` to 7,519,960 bytes. The explicit `aarch64-apple-darwin` stable
release with version and build metadata is 7,445,424 bytes. Set its
limit to 7,519,879 bytes, down from 7,769,454. Both are measured size
plus 1%, rounded up. The small release is 57 bytes below its existing
limit, so keep that limit. The other native limits do not
change.

### Remaining native blocks

Measure the `da79b850` executable with the same linker wrapper and
asset options as above, but keep the release strip setting. The mapped
executable matches the regular stripped executable byte for byte.

| Block | Linked bytes |
| --- | ---: |
| `__TEXT,__text` | 5,204,776 |
| `__TEXT,__const` | 814,732 |
| `__TEXT,__cstring` | 127,707 |
| `__DATA_CONST,__const` | 231,032 |
| Other file bytes (metadata, other sections, alignment) | 369,353 |
| **Total** | **6,747,600** |

The 200 largest text atoms account for 1,465,852 bytes. The table below
lists named Rust owners and bundled SQLite at or above 20,000 bytes. It
includes exact source matches for 150,350 asset bytes, the 20,736-byte
route table (all 288 path pointers checked), and 65,131 bytes of Unicode
range atoms. To find the last group, encode the generated range pairs as
the same base-128 gaps and lengths, or as the original 32-bit endpoints
for Perl word ranges, then match the complete atom. Count one atom once.
Do not add these source bytes again to the owner totals.

The owner totals are lower bounds, not complete per-crate link costs.
Smaller named owners sum to 189,552 bytes. Another 986,721 atom bytes
(353,996 text and 632,725 constants) are unnamed or do not have a safe
owner assignment. LTO can also put one crate's code in another crate's
atom. These figures do not assign unknown bytes by size or by proximity.

| Owner | Text | Constants | Total | Reason to keep it |
| --- | ---: | ---: | ---: | --- |
| `vis-core` | 631,072 | 121,610 | 752,682 | Wire routes, session operations, events and service ports. |
| `vis-gateway` | 703,204 | 0 | 703,204 | Native gateway, CLI and services, turn execution and worker connections. |
| `libsqlite3-sys` (SQLite C) | 602,660 | 64,973 | 667,633 | Bundled generation-27 store, query planner, WAL and FTS5. Keep the same SQLite on each host. |
| `core` | 453,012 | 20,120 | 473,132 | Core language support, collections, sorting and formatting monomorphs. |
| `alloc` | 311,328 | 0 | 311,328 | Owned strings, maps, results and stream buffers. |
| `ring` | 104,724 | 182,292 | 287,016 | Provider TLS crypto and Web Push signing; includes P-256 and Ed25519 data. |
| `vis-store-sqlite` | 201,448 | 15,033 | 216,481 | Native store statements, row decoding and write and restore paths. |
| `regex-syntax` | 56,924 | 94,899 | 151,823 | Regex parsing, Unicode aliases, folds and matching semantics. |
| `regex-automata` | 142,336 | 0 | 142,336 | Unicode regex and glob and ignore matching with bounded search. |
| `tokio` | 139,820 | 32 | 139,852 | Native socket, file, process, task and timer I/O. |
| `rustls` | 128,620 | 116 | 128,736 | TLS protocol over the selected socket or proxy tunnel. |
| `vis-providers` | 114,404 | 6,784 | 121,188 | Provider-independent wire dialects and model metadata. |
| `serde_json` | 115,768 | 1,296 | 117,064 | Typed provider, credential, storage and handshake JSON. |
| `vis-providers-native` | 114,520 | 1,024 | 115,544 | Provider streams, HTTP and credentials and OAuth. |
| `std` | 110,208 | 0 | 110,208 | Native I/O, synchronization, panic log and platform support. |
| `vis-tools` | 105,184 | 0 | 105,184 | Tool contracts, Unicode search and task results. |
| `vis-engine` | 90,452 | 1,486 | 91,938 | Turn loop, message assembly, history, prompts and goal handling. |
| `vis-guest-native` | 69,512 | 0 | 69,512 | Worker launch, IPC and runtime process supervision. |
| `vis-model` | 65,156 | 0 | 65,156 | Selection, retries, fallbacks and provider reply management. |
| `aho-corasick` | 52,124 | 0 | 52,124 | Literal search and regex prefilters shared with ignore matching. |
| `vis-tools-native` | 49,732 | 0 | 49,732 | Filesystem, Bash and task bindings. |
| `ruzstd` | 38,504 | 0 | 38,504 | One Zstandard decoder for packed cold assets and store payloads. |
| `vis-guest` | 36,660 | 0 | 36,660 | Runtime frames, value codec and worker handshake. |
| `vis-config` | 29,572 | 5,437 | 35,009 | Settings, YAML load, schema and runtime configuration. |
| `hyper` | 32,532 | 0 | 32,532 | Gateway HTTP framing and CLI HTTP/1 connection. |
| `http` | 32,440 | 0 | 32,440 | Validated method, header and URI types shared by the HTTP stacks. |
| `hashbrown` | 27,548 | 0 | 27,548 | Map operations used across the wire, store and router paths. |
| `vis-codec` | 27,404 | 0 | 27,404 | Shared canonical wire values, compression, event framing and hashes. |
| `vis-mcp-native` | 27,136 | 0 | 27,136 | MCP connection and process protocol. |
| `yaml-rust` | 25,520 | 0 | 25,520 | YAML syntax and anchors for existing native Vis configuration. |
| `vis-jail-native` | 22,220 | 0 | 22,220 | Platform jail setup and host process integration. |
| `vis-contract` | 600 | 20,736 | 21,336 | Route descriptors and shared wire contracts. |

At 6,747,600 bytes, micro is 2,247,600 bytes above the 4,500,000-byte target.
The size above is the linked size, not a proof that each block cannot get
smaller. No remaining large dependency has a known replacement by a small
function with the same behavior. The next three probes are estimates, not
size claims:

1. Test a reviewed, smaller constant-time P-256 implementation. The current
   P-256 table occupies 151,552 bytes. A smaller table could save 95,000 to
   135,000 bytes after replacement code. Check TLS, OAuth and Web Push;
   do not change the supported algorithms or trust checks.
2. Share cold route validation, event emission and response assembly.
   The map has 407,980 text bytes for symbols that name `vis_core::routes`
   and 81,088 that name native provider routes. A common path for work that
   these routes repeat could save 40,000 to 90,000 bytes. Measure state-machine
   code after LTO and replay the affected exchanges before keeping the change.
3. Test shared CLI and provider HTTP/1 framing. Symbols that name the Hyper
   client and HTTP/1 engine account for 8,732 and 28,060 text bytes. Reuse
   only framing that has the same checks to try to save 8,000 to 20,000 bytes.
   Keep the gateway's server, deadline, proxy, stream and auth behavior.

These three probes cannot close the full gap by themselves.


## Provider follow-up probes

Base `695166f2` with stable Rust, macOS arm64, and two jobs: `vis-micro`
7,528,880 bytes. These probes are not in the build:

| Probe | Bytes | Change |
| --- | ---: | ---: |
| Box 12 native provider route futures at shared call sites | 7,528,928 | +48 |
| Share SSE framing, the timeout race and auth status encoding | 7,528,912 | +32 |

Neither probe saved space. The native provider size target is open.

On base `d01232b5`, the macOS arm64 stable release measures 7,562,112
bytes for `vis-micro`. With the provider changes it measures 7,578,880
bytes (+16,768). These bytes include durable Threads cursors, the source
cache namespace, managed project sign-in, and structured watchdog notices.
The full stable release is 8,875,856 bytes. These
measurements do not qualify the small standard library release.
## Wave 6, size7 baseline

The first default small-std release builds on `695166f2` are 6,830,928
bytes for `vis-micro` and 8,061,584 bytes for `vis`, on macOS arm64.
Micro is 83,328 bytes larger than the prior size slice on `da79b850`.
The base adds package and MCP operations, provider continuity and runtime
input work. This comparison does not isolate those features. The initial
measured baseline plus 1%, rounded up, was 6,899,238 bytes. The base now
sets a lower limit from a newer measurement.

### Share the Council publish future

The HTTP routes and host callbacks used two large poll bodies for Council
publish. Put the inner future behind one local boxed future. The public
async function and the order of its checks and store calls do not change.
The native micro text section drops from 5,287,928 to 5,276,788 bytes.
Mach-O alignment makes the change in the stripped micro image smaller.

| macOS arm64 probe on `120755ff` | `vis-micro` | `vis` |
| --- | ---: | ---: |
| Before native source probes | 6,830,928 | 8,061,584 |
| Value reader for turn submission only | 6,847,456 | 8,061,600 |
| Value reader and shared Council future | 6,830,848 | 8,044,992 |
| Shared Council future only | 6,830,832 | 8,044,960 |

A test compared the temporary submission reader against the Serde-derived
reader for maps, arrays, defaults and invalid values. The reader did not
reduce either native product. Keep only the shared Council future, which
saves 16,624 bytes in `vis` and reduces micro text.

See the [link map snapshot](SIZE-LINK-MAP.md) for individual modules,
large poll bodies, Serde readers and constants.

### Dependency probes

Use the existing Zstandard frame decoder directly. Decode one block at a
time, keep its window limit, and check the number of bytes before copying
new output. Keep the same size, checksum and trailing-byte checks. This
removes the `Read` adapter from the path for packed assets and VISJ1. Both
paths still use one decoder; the Rust encoder does not change.

| macOS arm64 probe on `120755ff` | `vis-micro` | `vis` |
| --- | ---: | ---: |
| Before dependency probes | 6,830,832 | 8,044,960 |
| Direct Zstandard frame reader | 6,797,424 | 8,028,080 |
| Direct frame reader and PikeVM for tool patterns | 6,797,504 | 8,028,112 |

Keep the frame reader. It saves 33,408 bytes in micro and 16,880 in full.
The test for VISJ1 uses recorded compressed data. The decoder tests cover
multi-block frames, output limits, checksums and bytes after a frame.
Repacking the same eight assets with Zstandard 1.5.7 level 22 instead of
19 changes the packed total from 150,555 to 150,505 bytes. Keep level 19.

The PikeVM probe keeps Unicode and the same pattern tests. It does not
remove the parser or Unicode data. The native `ignore` and `globset`
path still uses the meta engine, and `vis` has the tokenizer dependency.
Keep the current
matcher: the two native files grow when measured with the frame reader.

The production Tokio feature set is `rt`, `net`, `time`, `io-util`,
`sync`, `signal`, `process` and `macros`. The gateway uses the local
executor, socket and worker pipes, timers, shutdown signals, channels and
credential and Git child processes. It does not link the multithreaded
runtime or Tokio filesystem feature. `macros` expands at compile time.
There is no external `h2` package in micro: Hyper enables HTTP/1 only.
The separate bounded HTTP/2 push path is in `vis-providers-native`.
The `jsonschema` dependency is for tests, not the product. Keep the
measured SQLite compile options and bundled generation-27 store.

An isolated HTTP/1 loopback server and client were 171,568 bytes with
small request and response readers, or 305,088 bytes with Hyper. This is
not a product saving. The initial micro map has 32,500 text bytes owned by
Hyper and 32,432 by `http`. The small probe does not implement the gateway's
stream and trailer framing, pipelining, deadlines or full validation. Do
not replace the gateway server or CLI client with it.

A 36,952-byte macOS Network.framework and Security.framework client
negotiates TLS 1.3, verifies the test CA and server name, and completes an
HTTP request on a checked loopback address. It rejects the same server
without the test CA. The 34,408-byte system curl probe could not negotiate
TLS 1.3 with its Secure Transport backend or select its OpenSSL backend.
The Network.framework probe does not accept a stream from an established
HTTP CONNECT tunnel. No Windows Schannel run was available. This is not a
replacement for native provider TLS. The ring tables also serve VAPID and
Web Push, so platform TLS alone does not remove all ring code or data.

### Compiler options on `c51d00ca`

These trials use the size7 source, native small-std release builds and the
pinned nightly compiler.

| Native compiler options | `vis-micro` | `vis` |
| --- | ---: | ---: |
| Default | 6,814,032 | 8,044,688 |
| Merge-function aliases and shared generics | 6,814,032 | 8,044,688 |
| Same options with virtual-function elimination on the final bin crate | 86,224 (invalid) | 86,224 (invalid) |
| No caller location detail and no derived `Debug` output | 6,613,280 | 7,810,480 |

Applying `-Zvirtual-function-elimination` to all target invocations fails
Cargo's compiler query: the flag requires fat LTO. Applying it only to
the final bin crate links both files, but both trap on `--version`.
The smaller files are not valid releases. The `location-detail=none` and
`fmt-debug=none` trial removes information from diagnostics. A small Rust
program loses the original caller file name and its derived `Debug`
output with these options. The native panic logger uses the caller file
name. Keep the current native flags and panic hook.

### Link options on `c51d00ca`

The macOS arm64 target already uses `apple-m1` and `-dead_strip`.
Requesting `apple-m1` explicitly gives the same target configuration. A
newer host CPU is not a release target.

| macOS arm64 link of the size7 objects | `vis-micro` | `vis` |
| --- | ---: | ---: |
| Default shipping link | 6,814,032 | 8,044,688 |
| Apple linker, macOS 26.5 SDK, same strip as the LLD probe | 6,819,208 | 8,049,880 |
| LLD 21.1.8, macOS 26.5 SDK, ICF off | 6,653,280 | 7,850,880 |
| LLD 21.1.8, macOS 26.5 SDK, ICF safe | 6,585,136 | 7,782,432 |
| LLD 21.1.8, macOS 26.5 SDK, ICF all | 6,585,136 | 7,782,432 |

Use the same Apple strip options for the four SDK probe rows. The SDK
and strip choices differ from the shipping row. Both LLD outputs with
safe ICF pass code-signature verification and start their version command.
The safe ICF micro passes 318 staged recorded exchanges. Six manual
exchanges are not staged. Do not select this linker for releases. LLD 21
cannot read the `arm64e.x1` TAPI entries in the current macOS 27 SDK, and
the older SDK link is not verified on the minimum macOS version. This is
not a new Linux run. The earlier Linux LLD 14 cross-link measured 167,968
bytes less with `--icf=all`, but did not run. Keep the default linker on
both platforms.

### Rebase on `c51d00ca`

| Build | `vis-micro` | `vis` |
| --- | ---: | ---: |
| Base `c51d00ca` | 6,864,064 | 8,078,176 |
| Shared Council future and direct frame reader | 6,814,032 | 8,044,688 |
| Change on that base | -50,032 | -33,488 |

Both native measurements use stripped small-std releases for macOS arm64.
Micro text drops from 5,306,512 to 5,279,368 bytes and full text drops
from 6,076,888 to 6,049,492 bytes. The old micro limit of 6,613,351 bytes was
already too low for that base. See the later measurement for the limits.

### Rebase on `d01232b5`

| Build | `vis-micro` | `vis` |
| --- | ---: | ---: |
| Base `d01232b5` | 6,864,096 | 8,078,208 |
| Shared Council future and direct frame reader | 6,830,576 | 8,044,704 |
| Change on that base | -33,520 | -33,504 |

Use the same stripped small-std release builds for both native rows.
The base micro measures 16 bytes more than its limit
in this worktree. The cut lets the small micro limit go down to 6,850,000
bytes. No other limit changes.

### Evidence for the 4,500,000-byte target

The rebased micro release is still 2,330,576 bytes above the target. These
selected blocks come from the initial size7 link map, not the rebased
binary. They show which behavior a change must keep. They do not prove a
lower bound, and removing one dependency does not remove all its atoms.

| Block | Linked bytes | Required behavior |
| --- | ---: | --- |
| Gateway and core named text | 1,378,152 | Native host ports, route checks, wire types, session and turn operations. |
| Rust `core`, `alloc` and `std`, named text and constants | 913,816 | Owned values, collections, formatting, I/O and panic reports. |
| SQLite C and Rust store, named text and C constants | 869,441 | The generation-27 database, FTS5, WAL and transaction and restore semantics. The prior system SQLite probe did not support macOS 11. |
| Rustls and ring, named text and constants | 415,756 | Trusted TLS 1.2 and 1.3, the provider proxy path, and Web Push signing and encryption. |
| Regex engines, parser and named fold table | 281,044 | Unicode tool patterns, case folding and repository ignore rules. |
| Tokio, Hyper and `http`, named text and constants | 210,356 | Socket, process and timer I/O; bounded client and server exchanges and streams. |
| Packed data matched by content | 150,555 | Route schemas, database schema, prompts, view rules and model and voice data. |
| Serde JSON, named text and constants | 120,088 | JSON validation and exact wire and store types. |

No tested dependency or compiler change closes the gap. A split native
package could move some bytes out of the executable. Count all package
bytes and check installed and standalone behavior before making that
choice. Do not remove routes, supported files or platform support to
reach the executable target.

## ATIF import

| Measurement | Before | After | Change |
| --- | ---: | ---: | ---: |
| Stable macOS arm64 `vis-micro` | 7,595,344 | 7,628,512 | +33,168 |
| Stable macOS arm64 `vis` | 8,892,304 | 8,908,944 | +16,640 |

The native binaries include the shared ATIF decoder and import plan.
No dependency changed.

## SDK2 support

These stripped stable macOS arm64 builds use the same release profile as the
`475a581d` control. All sizes are bytes.

| Build | `vis-micro` | `vis` |
| --- | ---: | ---: |
| Base `475a581d` | 7,595,344 | 8,892,304 |
| SDK scope, jail, wire and Council changes (`57c5302f`) | 7,661,968 | 8,942,368 |
| With the bounded native worker cache (`9129408d`) | 7,695,152 | 8,975,536 |
| Stable change from base | +99,808 | +83,232 |

The first group adds scoped loose extension discovery, manifest and View
validation, owned MCP launch policy, and Council task and event handling. The
worker cache adds 33,184 bytes to micro and 33,168 bytes to full. It keeps
live guest Task objects across turns without adding restore callbacks. The
cache is native only.

The stripped small-std macOS arm64 micro build uses the pinned nightly and
Apple linker. The `475a581d` control from size8 is 6,897,264 bytes (5,346,684
text). SDK2 is 6,980,464 bytes (5,416,540 text): +83,200 file bytes and
+69,856 text bytes. SDK2 is 130,464 bytes above the small-std limit. The
control is already 47,264 bytes above that limit. No dependency or limit
changed.

### Rebase on `59581fa4`

Both controls and candidates use the same worktree and macOS arm64 toolchain.
The candidate is `a4db1d50`. The stable builds are stripped. Sizes are bytes.

| Build | `vis-micro` | `vis` |
| --- | ---: | ---: |
| Base `59581fa4` | 7,809,920 | 9,073,856 |
| SDK2 `a4db1d50` | 7,893,200 | 9,173,632 |
| Change | +83,280 | +99,776 |

The stable host size gates pass. No dependency or limit changed in SDK2.

The pinned-nightly small-std `vis-micro` is 7,161,968 bytes (5,399,780 text).
The `59581fa4` control is 7,095,280 bytes (5,329,860 text). The change is
+66,688 file bytes and +69,920 text bytes. SDK2 is 49,824 bytes above the
unchanged 7,112,144-byte small-std limit on this base. This does not block the
stable fallback.


## Wave 6, size8 historical trials

These trials predate `511c38be`. They record measurements of the former
vendored regex package; the rebased build uses published `regex-syntax`
0.8.12 and does not use the packed Unicode tables.

Measurements use stripped macOS arm64 builds, the pinned small standard
library, `VIS_VERSION=0.0.1`, and the full base commit as `VIS_BUILD_ID`.
Compare each alternative to a build with the same metadata. The
[link map](SIZE-LINK-MAP.md) accounts for the complete rebased file.
Its owner rows show where bytes link, not which crate can remove all of
them. Do not add savings from separate trials.

| Build on `faa6504e` | `vis-micro` bytes | `vis` bytes |
| --- | ---: | ---: |
| Base, Apple linker | 6,897,264 | 8,111,376 |
| Share the native store's reply wait, Apple linker | 6,897,264 | 8,111,360 |
| Shared wait and packed Unicode tables, Apple linker | 6,864,240 | — |
| Shared wait and pinned LLD with safe code folding | 6,714,848 | — |
| Shared wait, packed Unicode tables and pinned LLD | 6,698,336 | 7,879,392 |

Rebuild both editions on `ab3dba80`, with matching fixed metadata:

| macOS arm64 small-std build | `vis-micro` bytes | `vis` bytes |
| --- | ---: | ---: |
| Base, Apple linker | 6,897,264 | 8,111,376 |
| Shared wait, packed Unicode, pinned LLD, SQLite flags, shared blocking task and cold reply reader | 6,648,480 | 7,862,592 |
| Change | -248,784 | -248,784 |

On the earlier base `4f4b3997`, the shared store wait changed micro from
6,863,888 to 6,847,376 bytes. It polls the existing erased reply future
and downcasts the successful result without a second async wrapper.
It does not change request order, the database thread or error handling.
On `faa6504e` the same cut changes linked text, but not the aligned micro
file size by itself.

Unicode range classes store three value bits and one continuation bit per
unit. Two units fit in one byte. The simple case fold table uses indexes
into the key array for one alternative, and a separate list for longer
mappings. The crate's 151 tests pass, including the test for each original
fold row. The original Unicode endpoints, Perl word table and search
syntax do not change. The standalone aarch64 Linux Clippy command reports
pre-existing vendor lints: the error messages and counts are the same
before and after the patch.

LLD 23.1.4 from the pinned Rust toolchain accepts the macOS 27.2 SDK.
Unlike the earlier LLD 21 probe, it does not need an older SDK. The two
new files still have a macOS 11.0 deployment target and verify with
`codesign --verify --strict`. Most of the change is in compact unwind
metadata: 178,552 bytes with Apple ld and 8,420 with LLD. The linker still
emits function starts and unwind data. This does not verify execution on
a macOS 11 host. Use this linker only for the macOS arm64 small build.
Keep the stable fallback linker and other targets unchanged. The initial
arm64 small cap was 6,718,432 bytes. After the cuts on `ab3dba80` it was
6,668,426 bytes (the measured size plus 0.3%, rounded up).

The prior `faa6504e` stable host build had 465 required micro exchanges,
and 13 required full exchanges. The stable outputs
on that build were 7,562,304 bytes for micro and 8,859,264 for full. The
stable host base without these cuts on `faa6504e` was 7,595,360 and
8,892,304 bytes.

On `ab3dba80` with all selected cuts, the stable host measures 7,545,504
bytes for micro and 8,842,496 for full. The stable explicit macOS arm64
build with release metadata measures 7,545,488 bytes for micro. The two
stable micro limits are 7,568,141 and 7,568,125 bytes, respectively. Both
use the measured size plus 0.3%, rounded up. Leave the unmeasured platform
limits unchanged.

The strict stable `VIS_BUILD_JOBS=2 bin/check` run passes 608 required
micro exchanges (52 sets) and 13 required full exchanges. All 288 OpenAPI operations have recordings. Both new native
unit tests pass. The optional SDK quick suite was not staged.

The small builds with default test metadata also pass all 608 micro
and 13 full exchanges. Both match the file sizes in the fixed-metadata
table, pass signature verification, and start with `--version`. Do not
use `VIS_VERSION=0.0.1` for the HTTP replay: it makes the recorded
0.8.8 client see the gateway as behind in two admin exchanges. One
fixed-metadata replay also reported a transcript block-ID mismatch that
did not recur in the default-metadata replay.

### SQLite and TLS trials

| Separate macOS arm64 trial on `4f4b3997` | `vis-micro` bytes | Result |
| --- | ---: | --- |
| Bundled SQLite and bundled TLS | 6,863,888 | Baseline. |
| System SQLite | 6,146,816 | Not for release. Local SQLite 3.54 passes an FTS5, JSON and `RETURNING` query. macOS 11 has SQLite 3.32, which cannot run `RETURNING`. The minimum OS does not change. |
| Omit authorizer, get-table and introspection APIs | 6,847,360 | Links with bundled SQLite. The standalone trial did not run the HTTP replay suite. |
| Ring with `OPENSSL_SMALL` | — | arm64 link fails: the P-256 base-point multiplication symbol is not in the archive. Keep the existing crypto build. |

The earlier platform TLS probe measured a stand-alone client. The
`w6/size8-trial-platform-tls` branch instead connects the gateway's
provider transport to a signed loopback-only `Network.framework` helper
through pipes. On the final source and fixed metadata it measures
6,346,720 bytes for `vis-micro` and 84,704 bytes for the helper. Count both:
6,431,424 bytes, or 217,056 fewer than the selected build. The helper
passes local TLS 1.2 and 1.3 handshakes and rejects an untrusted root.
The Rust transport fixture passes the same three cases. The gateway
image passes `--version`.

Reject the platform TLS trial. It cannot start TLS on the connected
CONNECT stream, use the same custom PEM trust setup or connect to live
provider hosts. The helper is an extra install file. There is no run on
macOS 11. Keep both bundled TLS versions, the trust verifier, proxy
behavior and ring signing and encryption. No TLS change is used on
Linux. A system SQLite build still needs the full data, FTS5 and WAL
behavior. Enabling `OMIT_INCRBLOB` in a later bundled probe fails the link
because FTS5 uses incremental blob reads and writes.

### Independent reductions

The reference for these trials is the 6,698,336-byte image with the
shared store wait, packed Unicode tables and pinned LLD. The two HTTP/TLS
trials use the `ab3dba80` base. The other isolated source trials use
`faa6504e`, where the reference is the same size. Results are file sizes,
not the sum of removed symbols. The branch names below are local
`w6/size8-trial-<name>` refs; they are not release branches.

| Change | Trial | `vis-micro` bytes | Decision |
| --- | --- | ---: | --- |
| Seven bundled SQLite compile options | `sqlite` | 6,681,696 | Keep. Leave incremental blob I/O and FTS5 enabled. |
| One erased Tokio blocking task type for native host jobs | `tokio` | 6,681,648 | Keep. Start the job before the first wait and keep the Tokio join error. |
| Shared `Value` reader for two cold runtime replies | `serde` | 6,681,808 | Keep. Accept the same object and positional forms as the derived readers. |
| Shared formatter for three cold agent error strings | `fmt` | 6,698,336 | No file saving. Leave the existing formatting. |
| A bounded handwritten H1 client and server on Tokio | `h1-pair` | 6,598,288 | Reject. This trial handles one request per connection. It lacks streaming request bodies, connection reuse, upgrades, and equivalent limits and deadlines. |
| Existing CLI routes through the provider H1 client | `http1` | 6,664,976 | Reject. Status, header and body-limit behavior differs. |
| Rustls with TLS 1.3 only | `tls13` | 6,648,464 | Reject. TLS 1.2 providers and proxy paths must still work. Ring still serves Web Push. |
| PikeVM only for `ignore` and `globset` | `regex-nfa` | 6,565,392 | Reject. The matches agree, but a directory or a large line can take much longer. |

The SQLite flags remove authorizer, get-table, introspection PRAGMAs,
statement completeness checks, declared type metadata, compile-option
diagnostics and deserialization. The flags do not remove the store's
FTS5, JSON, WAL, triggers, window functions, bind values or `RETURNING`.
The 39 store tests pass on macOS and in Linux arm64 and x64 containers
with Rust 1.100.1. The Linux images are the `rust:1.100.1-bookworm`
platform manifests `d53fff6893a79` (arm64) and `6245ad56f2f81` (x64).
The two container release binaries start and report their versions;
they measure 9,522,072 and 11,836,872 bytes. These are generic stable
builds, not the Linux release-cap builds. The system SQLite probe above
is macOS only; production uses the bundled copy on macOS and Linux.

The Tokio wrapper replaces 16 native blocking task instantiations with
one erased task. It keeps caller location, the eager spawn, and Tokio
join and detach behavior. It boxes the closure and result. The public
async executor, timers, shutdown, socket and worker-pipe support do not
change. The `ab-no-signal` trial removed Tokio's public signal feature
and both shutdown subscriptions. It only reduced the final-size reference
from 6,648,480 to 6,648,464 bytes. In a loopback fixture the selected
binary exited normally on SIGTERM and SIGINT. The trial exited with the
signal in both cases. Reject it. The named Tokio row moved from 112,061
to 111,797 bytes; process I/O still uses the signal registry.

The runtime reply reader shares one walker and compares the two
reply forms with the old Serde types in a test. It keeps string type,
arity, unknown-field rejection, display-source and prompt size checks.

For the `regex-nfa` trial, measure the full, hybrid-only and Pike-only
engines with the same patterns and data, six timed samples per case.
All match counts and hashes agree. Median times in milliseconds:

| Input | Full | Hybrid only | Pike only |
| --- | ---: | ---: | ---: |
| Paths | 20.651 | 20.721 | 796.373 |
| Source | 13.343 | 13.489 | 104.251 |
| Unicode | 3.553 | 6.113 | 9.203 |
| Wide lines | 18.910 | 18.389 | 769.292 |

### Compiler trials

Use the native arm64 small library. The names are local
`w6/size8-trial-<name>` refs with the compiler changes. The first four
rows compare with 6,698,336 bytes. These switches are not used in the
selected release.

| Trial | `vis-micro` bytes | Decision |
| --- | ---: | --- |
| `top-s`: `opt-level=s` for the HTTP, TLS and regex crates, Tokio, Serde JSON, ring, and `core`, `alloc`, `std` | 6,925,776 | The group is larger. Keep the release `z` profile. |
| `hot-2`: opt level 2 for `itoa`, `memchr`, `sha2` and `zmij` | 6,714,848 | Larger. Keep `z`. |
| `share`: `-Zshare-generics=yes` | 6,698,336 | No file saving. |
| `loc-none`: `-Zlocation-detail=none` | 6,564,928 | Reject. It removes the original caller file from panic reports. |
| `ab-outline4`: rerun the arm64 machine outliner four times on the 6,648,480-byte reference | 6,604,544 | Links, signs and starts. This is the first measurement, before the next base and HTTP replay check. |
| `ab-fmt-none`: `-Zfmt-debug=none` on the 6,648,480-byte final reference | 6,564,672 | Links, signs and starts. Derived `Debug` output is not equivalent. Reject. |
| `fmt-none` and `loc-none` together on `c51d00ca` | 6,613,280 | The 6,814,032-byte reference keeps derived `Debug` output. The trial removes it. Reject. |
| `ab-immediate`: `panic=immediate-abort` on the 6,648,480-byte final reference | 6,430,096 | Links, signs and starts. A panic bypasses the selected native hook and its diagnostics. Reject. |
| `immediate` on the earlier compiler trial above | 6,376,560 | Reject. The 7,276,000-byte stable reference keeps the native panic hook, message, location and backtrace. This is not a same-base reduction. |

The [LLVM copy table](SIZE-LLVM-LINES.md) lists the 100 most copied
functions in release IR. It includes 2,253,450 lines and 65,432 copies in
total before the link. Many copies disappear in optimization and the
link. Do not equate copies with removable image bytes. Share blocking
work and cold readers without changing the resident JSON or buffer model.

### Largest workspace families

These are named text bytes. The base is `ab3dba80` with Apple ld. Except for the store row, each
trial starts at the 6,698,336-byte reference above. The selected column
uses the combined build. Each separate source trial uses one shared
wait, poll body, or helper instead of repeated caller code. The resulting
executable size is the gate; a smaller module can move bytes elsewhere.

| Family | Base text | Reference text | Trial text | Trial file | Selected text | Change and decision |
| --- | ---: | ---: | ---: | ---: | ---: | --- |
| `vis_gateway::store` | 192,212 | 180,964 | 180,964 | 6,897,264 | 180,896 | Keep the shared erased reply wait. The trial file is the Apple-linker build with only that source cut. |
| `host::extensions` | 122,672 | 122,668 | 122,716 | 6,698,336 | 122,640 | `ext`: box the package load report future. No file saving. Keep package review, admission and start. |
| `host::runtime` | 92,844 | 92,836 | 92,892 | 6,698,352 | 91,636 | `runtime`: box runtime start and pin lookup. Reject the separate change. Keep the shared blocking task and the two cold readers. |
| `vis_core::agents` | 70,440 | 70,440 | 70,072 | 6,698,320 | 70,444 | `agents`: box control and spawn poll bodies. The 16-byte result is not enough to add allocations to these paths. |
| `vis_gateway::turns` | 60,844 | 60,828 | 60,704 | 6,698,336 | 60,812 | `turns`: box event publish and effect futures. No file saving. Keep routing, event order and delivery. |
| `routes::transcripts` | 57,524 | 57,524 | 57,608 | 6,698,336 | 57,492 | `traces`: share the reader/projection bodies out of line. No file saving. Keep output filtering and cursor rules. |
| `host::mcp` | 49,732 | 49,732 | 49,820 | 6,698,336 | 49,696 | `mcp`: box configuration and credential waits. Reject the separate change. Keep the shared blocking task. |
| `vis_engine::driver` | 54,692 | 54,688 | 55,148 | 6,698,352 | 54,636 | `driver`: poll the interrupt race through a dyn future. Reject. Keep cancellation, output and wake order. |

### Rebase on `475a581d`

The native documents above keep the earlier references for their trials.
Rebuild the base and the selected changes with `475a581d` as the fixed
build identifier. These results use the macOS arm64 small standard library:

| Build | `vis-micro` bytes | `vis` bytes |
| --- | ---: | ---: |
| Base, Apple linker | 6,897,264 | 8,111,376 |
| The selected source changes and safe folding, default outliner | 6,664,992 | — |
| Same source and linker, four more LLVM machine outlining passes | 6,621,056 | 7,819,376 |
| Change from base | -276,208 | -292,000 |

The extra outlining passes share repeated arm64 instruction sequences.
They save 43,936 bytes against the same source with the default outliner.
Two paired loopback runs compared 24 blocks per route on the same host.
The median paired reply-time changes were -2.2% and -0.9% for health,
-2.4% and +3.1% for sessions, and -0.5% and +3.9% for OpenAPI. The
OpenAPI body digest matched. The spreads do not establish a speed change.
The extra passes apply only to the pinned macOS arm64 small build. This
outliner setting does not change stable, Linux or Windows builds. The macOS arm64 small micro cap
is now 6,640,920 bytes, or the measured size plus 0.3%, rounded up. Both
fixed-metadata binaries pass code-signature verification and `--version`.
The map and assembly account for the complete micro image.
The stable host builds are 7,545,504 bytes for `vis-micro` and 8,842,496
bytes for `vis`. The stable host micro cap is 7,568,141 bytes. The
explicit stable arm64 micro build with fixed metadata is 7,562,000
bytes. Its cap is 7,584,686 bytes.

The small `vis` passes the unmodified required replay, 13 of 13.
The unmodified small `vis-micro` replay twice hit the 10-second
`cover-session-run` limit. With a longer diagnostic wait, the unchanged
fixture matched 3 of 3 on the base, the default-outliner control and the
selected build. The base took 16.4 seconds and the selected build took
13.2 to 17.5 seconds on the shared host. A warm small replay reached the
75-second suite limit instead. With the wave 7 wait bounds
and process-group cleanup in a local test copy, all 608 required small
`vis-micro` exchanges and all 13 full exchanges match. No replay
fixture, comparison rule or tracked harness file changes in this slice.
The unmodified stable `bin/check` also passes on a warm repeat: 608 micro
and 13 full exchanges.

### Rebase on `ecd4a1e3`

The base and the selected builds use published `regex-syntax` 0.8.12.
The base uses the Apple linker. The selected small build uses pinned LLD
with safe folding and four more arm64 outlining passes. Both small builds
use `VIS_VERSION=0.0.1` and the full base commit as `VIS_BUILD_ID`.
Stable host builds use the default metadata.

| macOS arm64 `vis-micro` | Base bytes | Selected bytes | Change |
| --- | ---: | ---: | ---: |
| Small standard library | 7,111,936 | 6,868,784 | -243,152 |
| Stable host | 7,826,560 | 7,809,744 | -16,816 |

The explicit stable arm64 build with fixed metadata measures 7,809,664
bytes. The three macOS arm64 micro caps are the measured values plus
0.3%, rounded up: 6,889,391 small, 7,833,174 stable host and 7,833,093
explicit stable.

The matching link map assigns all 5,285,856 text and 1,382,693 constant
bytes. The binary also has 200,235 bytes outside these sections.

The unmodified stable `bin/check` passes: 288 of 288 OpenAPI operations
recorded, 608 micro exchanges and 13 full exchanges. The stable full binary
is 9,073,728 bytes. GNU arm64 Clippy passes for `vis-core`.

### Rebase on `7ccdb6d4`

Both builds use the published `regex-syntax` 0.8.12 crate. There is no
local patch. For small builds, use the same release metadata: version
`0.0.1` and the full base commit as the build identifier. The base uses
the Apple linker. The selected build uses pinned LLD, safe folding and
four more arm64 outlining passes. Stable host builds use default metadata.

| macOS arm64 `vis-micro` | Base bytes | Selected bytes | Change | Cap |
| --- | ---: | ---: | ---: | ---: |
| Small standard library | 7,178,608 | 6,935,600 | -243,008 | 6,956,407 |
| Stable host | 7,909,872 | 7,893,040 | -16,832 | 7,916,720 |
| Explicit stable, fixed metadata | — | 7,892,976 | — | 7,916,655 |

Each cap is the measured size plus 0.3%, rounded up. The selected Mach-O
keeps macOS 11.0 as its minimum. The matching link map assigns all
5,353,804 text and 1,387,693 constant bytes. The other 194,103 bytes are
outside these sections. The saved module map reproduces all three atom
and owner tables byte for byte.

The unmodified stable `bin/check` passes on this base. OpenAPI coverage
is 288 of 288 operations. The required sets match 608 micro exchanges,
and 13 full exchanges. The stable full executable
is 9,173,488 bytes. GNU arm64 Clippy passes for `vis-core`.
The SDK suite inputs were not staged for this check.

### GNU/Linux on the same base

These stripped `vis-micro` builds run in Ubuntu 22.04 containers with
GCC 11.4, GNU ld 2.38 and glibc 2.35. Stable builds use Rust 1.100.1;
small builds use the pinned nightly and the small standard library.
The two explicit release builds use `VIS_VERSION=0.0.1`. The stable
host builds use the default version. All builds use the full base commit
as `VIS_BUILD_ID`. All executables respond to `--version`.

| GNU/Linux `vis-micro` | Base bytes | Selected bytes | Change | Cap |
| --- | ---: | ---: | ---: | ---: |
| arm64 explicit stable | 9,981,272 | 9,935,896 | -45,376 | 9,965,704 |
| arm64 explicit small | 9,020,200 | 8,978,920 | -41,280 | 9,005,857 |
| arm64 stable host | 9,981,272 | 9,948,184 | -33,088 | shared |
| x86-64 explicit stable | 12,339,416 | 12,297,680 | -41,736 | 12,334,574 |
| x86-64 explicit small | 11,161,296 | 11,113,256 | -48,040 | 11,146,596 |
| x86-64 stable host | 12,337,752 | 12,295,984 | -41,768 | 12,332,872 |

Each cap adds 0.3% to the measured size and rounds up. The stable host
cap uses the larger of the two host measurements. The x86-64 small build
has a separate cap; the stable fallback uses the explicit stable cap.
The same-base pairs all get smaller. The caps are higher than the
inherited Linux caps because the Ubuntu 22.04 measurements exceed those
limits. The unmeasured macOS Intel and Windows caps do not change.
These are local container builds, not official CI release runs.

### Cargo-only rebase on `86cd160a`

The macOS arm64 measurements and caps do not change. At the same release
metadata, the ordinary small build is identical to the mapped image
apart from its Mach-O UUID and signature. The stable host micro build
is 7,893,040 bytes; only the build identifier, UUID and signature change.
The minimum macOS version stays at 11.0 for the small build.

The Cargo-only `bin/check` passes. It records all 288 operations and
matches 608 micro and 13 full exchanges. Full `vis` is
9,173,488 bytes. Strict GNU arm64 Clippy passes for
`vis-core`. The Linux code, lockfile and toolchain did not change. The
host and explicit release commands pass the same options to Cargo. Keep
the measured Linux caps.

### Floor evidence

The exact linked owner bytes for the selected `7ccdb6d4` image are in the
[link map](SIZE-LINK-MAP.md). The trial columns use their own earlier
references. To compare each pair below, use the same
map without assembly or module input for each trial and its reference.
This leaves some anonymous constants unattributed. It measures direction
and size with the same rule, not the full attribution of a trial.
A smaller third-party row can mean the bytes moved to a workspace crate.
The `File` column includes all bytes, and does not add savings from
independent alternatives or from incompatible builds.

| Owner | Selected exact bytes | Compared bytes before → after | Trial file | Reason to retain the remaining code |
| --- | ---: | ---: | ---: | --- |
| `sqlite` | 659,209 | 667,020 → 658,584 bundled; 0 C bytes linked in the system trial on `4f4b3997` | 6,681,696 bundled; 6,146,816 system | Bundled generation-27 SQL, FTS5, WAL and `RETURNING` must work on macOS 11. System SQLite moves C code outside the image but fails that OS requirement. Keep the seven omissions only. |
| `core` | 557,797 | 546,276 → 511,332 | 6,430,096 | Keep core collections, indexing, type and format code. Immediate abort bypasses panic reports. |
| `alloc` | 356,494 | 354,369 → 344,765 | 6,430,096 | Keep response bodies, JSON values, collections and strings. Immediate abort loses diagnostics, and shared generics did not reduce the image. |
| `ring` | 294,226 | 291,981 → 202,953 | 6,431,424 with helper | Platform TLS does not remove P-256 and symmetric crypto for Web Push and VAPID. The small C option does not link. |
| `regex_syntax` | 423,989 | 89,969 → 80,182 | 6,698,336 | The historical trial packed Unicode classes and folds. The rebased build uses the published Unicode tables. The trial file also has the linker and store changes. |
| `regex_automata` | 164,583 | 155,658 → 65,575 | 6,565,392 | PikeVM alone saves bytes but degrades matching time. Keep the faster paths used by `ignore` and `globset`. |
| `rustls` | 160,387 | 137,333 → 0 | 6,431,424 with helper | Platform TLS moves handshake code out of the image, but proxy tunnels, the trust verifier and provider connections must still work. |
| `tokio` | 117,929 | 144,316 → 112,053 | 6,681,648 | Keep one erased blocking task and the current-thread executor, timings, process I/O and cancellation. |
| `serde_json` | 134,986 | 130,908 → 130,860 | 6,681,808 | Keep the cold reader. The remaining code accepts exact JSON and streams for routes, providers and the store. |
| `std` | 126,978 | 121,296 → 106,094 | 6,430,096 | Keep OS I/O, native logging and panic hook output. Caller location and immediate abort changes do not preserve diagnostics. |
| `hyper` | 40,802 | 35,149 → 0 | 6,598,288 | The handwritten pair does not preserve streaming, reuse, upgrades, deadlines and limits. |
| `http` | 35,703 | 33,067 → 23,015 | 6,598,288 | Shared URI, header and method parsing remains in provider code. Replacing the gateway H1 paths does not remove it. |
| `aho_corasick` | 58,031 | 55,903 → 72,808 | 6,925,776 | The group `s` trial grows. Keep the literal search used by the current match engines. |
| `ruzstd` | 31,169 | 28,366 → 28,551 | 6,925,776 | Retain the size7 direct frame decoder, byte limits, checksums and VISJ1 fixture compatibility. The group trial does not change this crate directly. |
| `sha2` | 2,048 | 2,096 → 7,736 | 6,714,848 | Keep the size profile and stream hashing. The higher opt level grows the implementation. |

The selected build exceeds 4,500,000 bytes by 2,435,600 bytes. Even the
6,146,816-byte system SQLite trial on the earlier base exceeds the target
by 1,646,816 bytes and breaks the minimum OS. The smaller disjoint trials
are not interchangeable: the TLS and HTTP trials lose supported
behavior, the slow pattern engine keeps syntax but loses response time,
and the compiler trials lose diagnostics. These measurements do not
prove a minimum size. Keep the 4,500,000-byte target. Next, measure a
native package split with whole-package bytes and the unchanged wire and
installed behavior, before choosing whether to move code out of the
standalone executable.

## Size9 native trials on `dc9a89f2`

These are isolated stripped `vis-micro` builds on macOS arm64 with the
pinned small standard library. The builds use Cargo, the existing
11.0 minimum OS, `VIS_VERSION=0.0.1`, and the same base `VIS_BUILD_ID`.
The control measures 7,119,232 bytes. A positive value saves bytes.

| Trial | File bytes | Bytes saved | Risk and decision |
| --- | ---: | ---: | --- |
| Rustls `ring`, no client-key loader | 7,119,104 | 128 | The client already uses no client authentication. The change saves too little to keep a custom provider. |
| Rustls `ring`, AES-128 only, X25519 and P-256 | 7,119,104 | 128 | Reduces the cipher and group choices. The provider fixtures cannot verify a remote handshake. Keep the full set. |
| Rustls `aws-lc-rs` | 7,807,856 | -688,624 | Web Push and voice still need `ring`. Do not link the second provider. |
| `native-tls`, Secure Transport | 6,820,624 | 298,608 | Uses the same HTTP port and proxy tunnel. The local test negotiates TLS 1.2 with a custom CA and HTTP/1.1 ALPN, but rejects a TLS 1.3-only peer. The trial also drops the native TLS config type. Do not select. |
| Ordered JSON for OAuth credential outputs | 7,119,232 | 0 | Does not shrink the image. Keep the current writer and duplicate-key behavior. |
| Erased JSON readers for the worker pump | 7,186,608 | -67,376 | An erased reader still needs each schema visitor. Keep the typed worker reads. |
| Shared erased blocking task at five more host call sites | 7,119,104 | 128 | The closures still contain each operation. The extra allocation is not useful for this cut. |
| Reuse the linked regex engine in the path policy | 7,102,448 | 16,784 | Changes which rules are valid: 681 differences in 45,247 generated patterns. 2,642,283 path checks agree where both engines accept the rule. Keep the existing policy grammar and limits. |
| Omit SQLite ALTER TABLE and REINDEX, with two small omissions | No link | — | The bundled parser still calls the omitted functions. Keep both. |
| Omit just SQLite TCL variable suffixes and the case-sensitive LIKE PRAGMA | 7,119,232 | 0 | Does not shrink the image. Keep the existing parser and PRAGMA. |
| Omit SQLite STAT4 | 7,119,184 | 48 | Changes query planning on a database with saved statistics. Keep STAT4. |

`rustc -C help` has no stable control that is equal to
`-Zlocation-detail`. The current small build keeps the caller file.
Native panic messages, the panic hook, and `Debug` output stay intact.
No inference crate or inference sidecar is linked into `vis-micro`.
Micro keeps the same protocol and the absent-port responses.

### Stable macOS arm64 release

The stable Rust 1.100.1 build can rerun the arm64 machine outliner with
`-Cllvm-args`. This reuses the option in the small build. It uses no `-Z`
flag and keeps the usual macOS linker, panic location and panic hook.
It does not set the option for debug builds, other targets or custom
Rust flags supplied in the environment. The two measured stable
executables report macOS 11.0 and pass signature and version checks.

| Build | Before | After | Bytes saved | Limit (+0.3%, rounded up) |
| --- | ---: | ---: | ---: | ---: |
| Stable host `vis-micro` | 8,076,608 | 8,033,104 | 43,504 | 8,057,204 |
| Explicit stable `vis-micro` | 8,076,560 | 8,033,056 | 43,504 | 8,057,156 |
| Small `vis-micro` | 7,119,232 | 7,119,232 | 0 | 7,140,590 |

The stable `vis` file is 9,331,264 bytes without libraries. Its 102
required full exchanges match with the pinned manual, runtime and model
assets staged. The selected small build is still 2,619,232 bytes over
the target. The smaller TLS build loses TLS 1.3 and is not a compatible
floor. A further large reduction needs a measured package split or an
explicit change to the standalone requirements. No trial here proves
that a compatible 4,500,000-byte executable is reachable.

### Recheck on `cd9396f2`

The macOS arm64 host control uses the prior `bin/build` with the same
source and stable toolchain. The explicit stable target uses the recorded
control on the same source and fixed release metadata. The small build
already uses this outliner setting.

| Build | Control bytes | Measured bytes | Bytes saved | New limit |
| --- | ---: | ---: | ---: | ---: |
| Stable host `vis-micro` | 8,059,968 | 8,016,448 | 43,520 | 8,040,498 |
| Explicit stable `vis-micro` | 8,059,920 | 8,016,384 | 43,536 | 8,040,434 |
| Small `vis-micro` | 7,102,576 | 7,102,576 | 0 | 7,123,884 |

Each limit is the measurement plus 0.3%, rounded up. The small build
remains 2,602,576 bytes above the target. All three builds report macOS
11.0 and pass signature and version checks. Stable `vis` measures
9,331,088 bytes without sidecars. The stable micro build matches all
745 required exchanges. With the pinned local speech packs, stable `vis`
matches all 102 required exchanges. A separate run with the pinned
trainer matches the two optional training exchanges in `vis`.

The micro reports for the two builds agree in all 73 sets: 810 matches,
22 existing differences, and no unimplemented or unstaged exchanges.
The two optional training exchanges run in a separate pass. They return
the same micro refusals in both builds.

With no argument, `bin/release` builds both macOS arm64 editions with the
pinned small standard library. The `vis-micro` and `vis` executables are
7,102,576 and 8,334,368 bytes. Their gzip archives are 120,865,228 and
134,002,515 bytes. The full archive includes the real inference libraries.
Both archives pass the release checks for text, checksums, manifests and
runtime pins. This local test does not notarize or publish the archives.

### GNU/Linux on `cd9396f2`

These are Ubuntu 22.04 Podman builds with glibc 2.35 and the same toolchains
as the previous GNU/Linux measurements. The explicit builds use version
`0.0.1`. Each executable starts and needs no glibc version above 2.34.
The arm64 and x86-64 host builds use one shared cap.

| `vis-micro` build | Previous bytes | Measured bytes | Inherited cap | Bytes over cap |
| --- | ---: | ---: | ---: | ---: |
| arm64 stable host | 9,948,184 | 10,189,928 | 12,332,872 | 0 |
| arm64 explicit stable | 9,935,896 | 10,169,448 | 9,965,704 | 203,744 |
| arm64 explicit small | 8,978,920 | 9,204,272 | 9,005,857 | 198,415 |
| x86-64 stable host | 12,295,984 | 12,600,656 | 12,332,872 | 267,784 |
| x86-64 explicit stable | 12,297,680 | 12,606,800 | 12,334,574 | 272,226 |
| x86-64 explicit small | 11,113,256 | 11,395,560 | 11,146,596 | 248,964 |

The macOS option does not change GNU/Linux builds. Leave all Linux caps
unchanged. The explicit builds exceed the inherited release gates. These
measurements do not run the full Linux integration or release tests.

### macOS arm64 on `c9240a6e`

The host control uses `bin/build` from `c9240a6e` with the same source.
Both stable builds use Rust 1.100.1. The explicit stable build uses
version `0.0.1` and the full base commit as the build ID. The small build
uses the same outliner option as before this change.

| `vis-micro` build | Control bytes | Measured bytes | Cap |
| --- | ---: | ---: | ---: |
| Stable host | 8,093,296 | 8,049,888 | 8,074,038 |
| Explicit stable | Not measured | 8,049,840 | 8,073,990 |
| Explicit small | Unchanged option | 7,135,920 | 7,140,590 |

The stable host cut saves 43,408 bytes. The two lower caps add 0.3% and
round up. Do not raise the small cap to the 7,157,328 bytes that this
margin would give. The small executable remains 2,635,920 bytes above the
4,500,000-byte target.

The zero-argument `bin/release` builds both native editions from
`6643c302`, before the cap changes. It packs small `vis-micro` and `vis`
executables of 7,135,920 and 8,367,680 bytes. The gzip archives are
120,885,110 and 134,022,079 bytes. The full bundle has 33,196,423 bytes of
real inference libraries. Both archives pass the text, checksum, manifest
and runtime-pin checks. This test does not notarize or publish the archives.

Stable `vis` measures 9,347,984 bytes without libraries. The stable builds
match 745 required micro and 102 required full exchanges with the manual,
runtime and local inference packs staged. The before and after micro
reports have the same counts and first difference in all 73 sets: 811
matches, 19 existing differences, and no unimplemented exchanges. The two
optional trainer exchanges are not staged in this recheck.

### GNU/Linux on `c9240a6e`

The Ubuntu 22.04 Podman builds use the same toolchains as the `cd9396f2`
checks. Each executable reports its version and uses no glibc symbol newer
than 2.34. The explicit builds use version `0.0.1`.

| `vis-micro` build | `cd9396f2` bytes | `c9240a6e` bytes | Inherited cap | Bytes over cap |
| --- | ---: | ---: | ---: | ---: |
| arm64 stable host | 10,189,928 | 10,218,600 | 12,332,872 | 0 |
| arm64 explicit stable | 10,169,448 | 10,206,312 | 9,965,704 | 240,608 |
| arm64 explicit small | 9,204,272 | 9,237,040 | 9,005,857 | 231,183 |
| x86-64 stable host | 12,600,656 | 12,660,528 | 12,332,872 | 327,656 |
| x86-64 explicit stable | 12,606,800 | 12,662,352 | 12,334,574 | 327,778 |
| x86-64 explicit small | 11,395,560 | 11,447,048 | 11,146,596 | 300,452 |

The host cap applies to both architectures. Do not raise it or the
explicit caps. The macOS outliner option does not change these builds.
This check measures executables only.

### Windows TLS trial on `c9240a6e`

A stable cross build for `x86_64-pc-windows-gnullvm` with LLVM-MinGW
23.1.7 measures 8,061,952 bytes with Rustls and `ring`. The same HTTP port
with `native-tls` and Schannel measures 7,611,392 bytes. It saves 450,560
bytes and imports `secur32.dll`. This is a link and size check only. It
does not test Windows TLS handshakes or the native TLS configuration API.
Do not select the trial or change the MSVC cap from this measurement.

## Loose extension discovery and worker View relay

These are stripped stable macOS arm64 builds. The full size does not include
inference sidecars. The earlier SDK2 measurement is the control
for the rebase on `7ccdb6d4`.

| Measurement | Before | After | Change |
| --- | ---: | ---: | ---: |
| `vis-micro` | 7,893,200 | 7,993,056 | +99,856 |
| `vis` | 9,173,632 | 9,273,504 | +99,872 |

The native change adds jailed discovery, frozen source checks, worker
callbacks and form validation. The
worker-form changes also extend the shared View registry. These
measurements show the change as a whole, not a byte count for each feature.

The stable host limits in `SIZES` pass. No size limit changed.
This slice did not measure the small standard library build.

### Rebase on `7480c49a`

The stripped stable macOS arm64 host build measures 7,992,912 bytes for
`vis-micro` and 9,273,504 bytes for `vis` without sidecars. The host
micro cap changes from 7,916,720 to 8,016,891 bytes: the measured size
plus 0.3%, rounded up. It includes the required jailed discovery and
relay code described above. The rebase keeps the shared blocking task
for the reviewed package scan.

The explicit stable arm64 build with fixed release metadata measures
7,992,800 bytes. Its cap changes from 7,916,655 to 8,016,779 bytes with
the same margin. No unmeasured platform or small build cap changes.

## Extension features on `7480c49a`

These stripped macOS arm64 builds use `bin/build` with two jobs. The
explicit target builds use `VIS_VERSION=0.0.1` and the base commit as
`VIS_BUILD_ID`. The small build uses the pinned nightly and the Size8
linker settings. The stable host build uses the normal `bin/check` flags.

| `vis-micro` build | Size8 control | With extension features | Change | Limit (+0.3%, rounded up) |
| --- | ---: | ---: | ---: | ---: |
| Stable host | 7,893,040 | 7,976,736 | +83,696 | 8,000,667 |
| Explicit stable | 7,892,976 | 7,976,688 | +83,712 | 8,000,619 |
| Small standard library | 6,935,600 | 7,035,664 | +100,064 | 7,056,771 |

The combined change adds reviewed extension settings, nested calls,
model-free automation receipts, View worker generations, MCP resume and
input, and SDK Bash task IDs, output logs and the terminal bridge. The
required replay covers extension callbacks, settings, Views, MCP and
both SDK Bash sets. The table measures the combined change, not the
cost of each feature. These are historical limits for this base.

## Extension features on `3447ddd9`

Use the same arm64 macOS builds as above. The explicit builds use the new
base commit as `VIS_BUILD_ID`.

| `vis-micro` build | Size in bytes | Old cap | New cap (+0.3%, rounded up) |
| --- | ---: | ---: | ---: |
| Stable host | 8,076,608 | 8,016,891 | 8,100,838 |
| Explicit stable | 8,076,560 | 8,016,779 | 8,100,790 |
| Small standard library | 7,119,232 | 6,956,407 | 7,140,590 |

The builds retain jailed discovery, call-owned worker forms and the
extension features above. The required replay also checks
the Bash attach command and task states. These limits cover the combined
change. No cap on another platform changes.

## Remove evaluation support on `3447ddd9`

The control is gateway `3447ddd9`. These are stripped stable macOS arm64
builds. The explicit arm64 build uses `VIS_VERSION=0.0.1` and the full
control commit as `VIS_BUILD_ID`.

| Measurement | Before | After | Change |
| --- | ---: | ---: | ---: |
| `vis-micro` | 7,992,912 | 7,976,256 | -16,656 |
| `vis` without sidecars | 9,273,504 | 9,256,848 | -16,656 |
| `vis-micro` explicit stable arm64 | 7,992,800 | 7,976,160 | -16,640 |

Sizes are bytes. The removal also reduces the gzip OpenAPI asset
from 143,755 to 140,437 bytes. It adds no dependency. The historical stable host
and explicit stable arm64 caps were 8,000,185 and 8,000,089 bytes. Each cap adds 0.3% to its
measurement and rounds up. No small build or other platform cap changes.

## Evaluation removal on `dc9a89f2`

The rebase keeps the extension changes on `dc9a89f2`. These
are stripped stable macOS arm64 builds. The explicit target uses
`VIS_VERSION=0.0.1` and the full base commit as `VIS_BUILD_ID`.

| Measurement | Rebased bytes | Cap (+0.3%, rounded up) |
| --- | ---: | ---: |
| `vis-micro`, host | 8,059,968 | 8,084,148 |
| `vis-micro`, explicit arm64 | 8,059,920 | 8,084,100 |

The stable native builds are each 16,640 bytes smaller than on the base.
The small standard library and other platform caps stay the same.

## Recheck on `5b5c7817`

The stable native host and explicit arm64 measurements stay at 8,059,968
and 8,059,920 bytes. The explicit build uses `VIS_VERSION=0.0.1` and the full
new base commit as `VIS_BUILD_ID`. Those caps stay at the measurements plus
0.3%, rounded up.

## Descriptor-only session workers

These stripped macOS arm64 builds use `VIS_VERSION=0.0.1` and
`VIS_BUILD_ID=cd9396f2c5a7e96f3b2e1beaf8571c680433cf1d` on both trees.
The baseline is `7ad7576e`. The new measurement is from `846f312b` on the
same base. The small build uses `nightly-2026-10-27`.

| `vis-micro` build | Baseline bytes | New bytes | Change | Cap |
| --- | ---: | ---: | ---: | ---: |
| Stable host | 8,083,248 | 7,949,680 | -133,568 | 7,973,530 |
| Stable explicit arm64 | 8,083,200 | 7,949,664 | -133,536 | 7,973,513 |
| Small standard library, arm64 | 7,169,312 | 7,035,872 | -133,440 | 7,056,980 |

Each cap adds 0.3% to the new size and rounds up. The sizes do not include
runtime packages. The gateway no longer links the legacy session protocol
or carries the legacy worker launch path. There is no new dependency.
The other caps do not change.

## Joined feature slices on `f729867c`

Three feature slices merged on the same base. Each one was below the
cap alone; together the stable macOS arm64 `vis-micro` is 8,109,968 bytes.
The two macOS arm64 stable caps are the measured size plus 0.3%, rounded up.
The next size slice measures all other caps again.

| Slice | Required behavior | Change in bytes |
| --- | --- | ---: |
| Base `cd9396f2` | — | 8,059,968 |
| browser9 | Shared context, trajectory and slash data | +16,656 |
| sdk3 | Activity and input View relay of loose tools, replay of settled tool calls | +16,688 |
| replay8 | MCP commands of the CLI, provider error prefix, workspace context | +16,656 |
| Joined | — | 8,109,968 |

| Cap | Old | New (+0.3%, rounded up) |
| --- | ---: | ---: |
| `vis_micro` | 8,100,838 | 8,134,298 |
| `vis_micro_aarch64_apple_darwin` | 8,100,790 | 8,134,250 |

## Runtime package descriptors (WS1)

These measurements compare `c9240a6e` with the WS1 host on the same macOS
arm64 worktree. The stripped release builds use stable Rust 1.100.1.

| Artifact | Base bytes | WS1 bytes | Change |
| --- | ---: | ---: | ---: |
| `vis-micro`, host | 8,093,296 | 8,109,888 | +16,592 |
| `vis`, host without sidecars | 9,407,120 | 9,407,200 | +80 |

The native binary adds strict descriptor parsing. The host cap and the
explicit macOS arm64 cap use the measured stable sizes (8,109,888 and
8,109,856 bytes). Remeasure after a merge. No dependency, small-std cap
or other platform cap changes.

## Loose extension access review (LX4)

These stripped macOS arm64 measurements use `VIS_VERSION=0.0.1` and
`VIS_BUILD_ID=4aa1bc019b40a0920e6309d4cbaa1cc7dcd1134c` on both trees.
The baseline is `4aa1bc01`. The small build uses `nightly-2026-10-27`.

| `vis-micro` build | Baseline bytes | LX4 bytes | Change | Cap |
| --- | ---: | ---: | ---: | ---: |
| Stable host | 7,949,696 | 8,049,968 | +100,272 | 8,074,118 |
| Stable explicit arm64 | 7,949,680 | 8,049,936 | +100,256 | 8,074,086 |
| Small standard library, arm64 | 7,035,888 | 7,136,064 | +100,176 | 7,157,473 |

Each cap adds 0.3% to the measured size and rounds up. LX4 adds approval
receipts, starts a new descriptor worker with the approved access, and
routes shell calls through the native jail. The shell and package bus
share one SDK reply encoder. LX4 has no new dependency.
No other cap changes in this measurement.
## Size10: GNU/Linux linked bytes

Base: `4b392cdf`. The Linux builds use Ubuntu 22.04, GCC 11.4 and glibc
2.35. Rust 1.100.1 uses GNU ld on arm64 and its LLD 23.1.5 on x86-64.
The small standard library uses `rust-toolchain-small`. Explicit builds
use `VIS_VERSION=0.0.1` and the full base commit for `VIS_BUILD_ID`.
The stable host builds use the default version. The host links in the
containers do not see the worktree Git directory. The explicit links
use the commit stamp. All sizes are bytes.

Read the sections with `readelf -W -S -l -d`. Count the on-disk sections,
not load segment memory. `Other` includes the remaining payloads,
headers and alignment. The unwind column includes the index and the
exception table. The two Linux hosts link glibc, libgcc and libm
as shared libraries. The larger file does not contain a static glibc.
Neither stripped file has debug sections. The link already collects
unused sections. The term `unwind` does not refer to debug symbols.

| Base build | File | Text | Read-only data | Unwind | Dynamic relocations | Relocated read-only data | Other |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| Linux arm64 stable host | 10,255,464 | 6,483,276 | 1,102,464 | 1,607,328 | 570,240 | 449,552 | 42,604 |
| Linux arm64 explicit stable | 10,267,752 | 6,494,028 | 1,102,464 | 1,607,560 | 570,288 | 449,600 | 43,812 |
| Linux arm64 explicit small | 9,273,904 | 5,883,108 | 1,098,552 | 1,532,084 | 419,664 | 300,264 | 40,232 |
| Linux x86-64 stable host | 12,711,664 | 8,783,713 | 1,164,537 | 1,698,116 | 578,280 | 451,128 | 35,890 |
| Linux x86-64 explicit stable | 12,713,808 | 8,786,209 | 1,164,537 | 1,697,604 | 578,568 | 451,288 | 35,602 |
| Linux x86-64 explicit small | 11,497,256 | 7,960,724 | 1,156,345 | 1,619,032 | 426,960 | 301,208 | 32,987 |
| macOS arm64 stable host | 8,083,184 | 6,176,292 | 1,099,209 | 141,132 | 15,568 | 456,712 | 194,271 |
| macOS x86-64 explicit stable | 10,517,160 | 8,796,853 | 1,083,570 | 81,556 | 15,672 | 455,144 | 84,365 |
| macOS arm64 explicit small | 7,169,248 | 5,552,532 | 1,073,449 | 9,336 | 12,928 | 304,472 | 216,531 |
| macOS x86-64 explicit small | 9,583,472 | 8,010,668 | 1,082,946 | 87,960 | 13,880 | 306,472 | 81,546 |

Linux uses DWARF frame records and ELF RELA records. For macOS, use
`otool -l`: `__TEXT,__const` and `__cstring` are read-only data,
`__DATA_CONST,__const` is relocated read-only data, and `LC_DYLD_INFO_ONLY`
records rebase and bind sizes. Compact unwind, DWARF frames and the
exception table occupy 141,132 bytes. The Linux arm64 host is 2,172,280
bytes larger. Its unwind data is 1,466,196 bytes larger and its dynamic
relocation entries are 554,672 bytes larger than the dyld opcodes.
On Linux this is not only an unwind change: x86-64 host text is
2,300,437 bytes larger than arm64 text. It accounts for 94% of the
difference between the two Linux host files. The explicit x86-64 links
have almost the same text size on Linux and macOS: 8,786,209 versus
8,796,853 bytes. The Linux link still uses 1,616,048 more unwind bytes
and 562,896 more dynamic relocation bytes than the macOS link.

The macOS x86-64 controls do not fit their inherited caps. The stable
build is 1,415,358 bytes over 9,101,802. The small build is 531,144 bytes
over 9,052,328. The arm64 small control is also 28,658 bytes over its
cap. The Intel caps last changed in `511c38be`. These measurements do
not isolate a required change that would justify an increase.

Use the objects from the same link to compare GNU ld and LLD. For the
owner table, link one more time without strip and run
`bin/size-report --sqlite-archive <same-build-libsqlite3.a> <named-image>`.
This counts named functions once per address, not anonymous constants
or unwind records. Fat LTO can put code from one crate into a function
owned by a different crate. These are attribution limits, not estimates
of what a dependency would save if removed.

| Named function owner | Linux arm64 explicit stable | Linux x86-64 explicit stable | macOS arm64 stable host |
| --- | ---: | ---: | ---: |
| `vis_gateway` | 993,736 | 1,543,806 | 934,072 |
| `core` | 841,600 | 1,163,700 | 805,484 |
| `vis_core` | 706,176 | 1,151,734 | 659,436 |
| SQLite C | 649,620 | 598,249 | 643,188 |
| C, shim or unknown | 406,844 | 62,208 | 450,284 |
| `alloc` | 371,844 | 563,574 | 346,788 |
| `vis_store_sqlite` | 225,292 | 374,915 | 214,212 |
| `std` | 205,348 | 260,438 | 185,180 |
| `regex_automata` | 148,380 | 226,050 | 131,200 |
| `rustls` | 137,656 | 190,698 | 128,948 |
| `serde_json` | 133,120 | 192,502 | 128,364 |
| `vis_providers_native` | 128,312 | 195,288 | 119,768 |
| `tokio` | 123,360 | 158,224 | 119,140 |
| `vis_tools` | 120,652 | 187,423 | 112,696 |
| `vis_providers` | 116,480 | 175,143 | 110,904 |
| `vis_jail_native` | 19,832 | 27,920 | 22,464 |
| Other named functions | 1,148,096 | 1,706,785 | 1,064,164 |
| Total named functions | 6,476,348 | 8,778,657 | 6,176,292 |

SQLite text is present on both platforms. This build uses the same
bundled library and flags. GCC compiles it with `-Os`, separate
function and data sections, and position-independent code. The gateway and core own 995,628 more named text bytes on Linux x86-64
than on Linux arm64. SQLite C owns fewer named bytes on x86-64. The jail
owns 27,920 bytes, not enough to explain the difference. The ownership
row for C and shims depends on the symbol names that the linker preserves.

### Duplicate code

LLD safe ICF uses address significance. Without that information it
cannot fold the functions from this arm64 Rust object. LLVM `-addrsig`
provides the information and does not change the file with ICF off.
LLD folds identical functions only where it can preserve address use.

| Arm64 explicit stable trial | File | Change from GNU ld |
| --- | ---: | ---: |
| GNU ld | 10,267,752 | — |
| LLD, same objects, ICF off | 10,259,520 | -8,232 |
| LLD, same objects, safe ICF | 10,259,520 | -8,232 |
| LLD, address significance, safe ICF | 10,084,208 | -183,544 |
| LLD, address significance, all ICF | 10,082,576 | -185,176 |
| LLD, address significance, all machine outlines (four reruns), ICF off | 10,297,856 | +30,104 |
| LLD, address significance, all machine outlines (four reruns), safe ICF | 10,129,904 | -137,848 |
| LLD, address significance, IR outliner, safe ICF | 10,084,208 | -183,544 |
| LLD, address significance, 32-byte outline limit (four reruns), ICF off | 9,942,352 | -325,400 |
| LLD, address significance, 32-byte outline limit (four reruns), safe ICF | 9,764,432 | -503,320 |

The extra outline passes save text but add many unwind records. In the
ICF-off pair the text shrinks by 148,096 bytes, but the two frame
sections grow by 185,416 bytes. Do not select a pass from text size
alone. The safe ICF row is only 1,632 bytes larger than all ICF. Do not
use all ICF, which can merge addresses that the program can compare.
Require at least 32 bytes of text benefit before the outliner adds a
helper. The unstripped ICF-off comparison goes from 24,059 named
outline functions to 8,165. The safe link with the higher limit has
18,124 more text bytes than the original GNU link, but 500,952 fewer
bytes of unwind data. This leaves the unwind data for functions that
remain in the executable. On arm64 small std the same options take
`vis-micro` from 9,273,904 to 8,796,872 bytes, a decrease of 477,032.

On x86-64, LLVM does not enable machine outlining by default. Enable
it and apply the same 32-byte minimum with four reruns. This is a
code generation option, not an instruction set requirement. The safe
folds save 241,248 bytes with stable std and 201,216 bytes with small std
when compared to the same objects with ICF off.

| x86-64 explicit build | Base | Outliner, ICF off | Outliner, safe ICF | Outliner, all ICF | Safe change |
| --- | ---: | ---: | ---: | ---: | ---: |
| Stable | 12,713,808 | 12,453,136 | 12,211,888 | 12,210,928 | -501,920 |
| Small | 11,497,256 | 11,284,200 | 11,082,984 | 11,081,960 | -414,272 |

Keep PIE, non-executable stack, full RELRO and `BIND_NOW`. Do not use
`-z norelro`. It does not remove the need for the relocated pointers,
and it leaves them writable after startup. Keep the `.eh_frame_hdr`
index for stack walks and the `.eh_frame` records. Do not use ELF RELR
which requires a newer glibc for this release. Native panic abort still
runs the hook. Do not use immediate abort or remove caller file names.

### Section totals after the duplicate folds

These are the explicit link trials above with safe ICF. The header,
exception table and frame records stay in the unwind column.

| GNU/Linux trial | File | Text | Read-only data | Unwind | Dynamic relocations | Relocated read-only data | Other |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| arm64 stable | 9,764,432 | 6,512,152 | 1,113,567 | 1,106,608 | 558,264 | 437,120 | 36,721 |
| arm64 small | 8,796,872 | 5,916,648 | 1,109,471 | 1,040,376 | 409,056 | 289,848 | 31,473 |
| x86-64 stable | 12,211,888 | 8,345,761 | 1,160,441 | 1,669,244 | 562,680 | 438,648 | 35,114 |
| x86-64 small | 11,082,984 | 7,614,868 | 1,156,345 | 1,577,472 | 412,968 | 290,776 | 30,555 |

### Next size measurements

These pools bound possible cuts. They are not savings estimates for a
compatible build. Measure each change alone before adding its effect to
another change.

| Area | Measured size or trial | Next test |
| --- | --- | --- |
| Linux unwind data | 1,040,376 bytes on arm64 small and 1,577,472 on x86-64 small. The selected arm64 stable link removes 500,952 bytes without removing the frame index. | Compare more outline cost limits and measure the final frame records. Keep equivalent stack walks and the panic hook. Do not remove the records or their index to reach a cap. |
| Bundled SQLite C | 598,249 to 649,620 named text bytes in the baseline links. The prior macOS system SQLite trial saves 534,880 whole-file bytes but does not support the minimum OS. | Test a smaller build of the same bundled source and SQL features. If a separate pinned library is an option, measure all package bytes and prove that the installed and standalone commands still work. Moving bytes is not a package saving. |
| Native Rust host text | `vis_gateway::host` is 730,146 named text bytes on Linux x86-64 stable. A prior test that erases five more host blocking tasks saves just 128 whole-file bytes. | Find the largest repeated concrete bodies after safe ICF, then test a shared body and keep the typed wire checks. Use whole-file bytes and the HTTP replay and real-archive checks, not the owner total, to decide. |

### macOS Intel small standard library

Use the same `0.0.1` version and base commit stamp for both builds. The
small standard library uses Xcode 27.2 and the pinned Rust nightly.
The linker does not change. The stable standard library does not use this
option.

| macOS x86-64 small build | File | Text | Compact unwind | DWARF frames |
| --- | ---: | ---: | ---: | ---: |
| Base | 9,583,472 | 8,010,668 | 87,784 | 176 |
| Four outline reruns | 8,986,824 | 7,319,405 | 162,696 | 176 |
| Change | -596,648 | -691,263 | +74,912 | 0 |

Share repeated short instruction runs. The text reduction is larger than
the increase in compact unwind. The executable passes `--version` under
Rosetta, and is 65,504 bytes below the old 9,052,328-byte limit. The stable
Intel measurement still exceeds its cap. Do not raise it on this evidence.

### Linux caps after the descriptor session change

Build `6654a228` on Ubuntu 22.04 with GCC 11.4. Use Rust 1.100.1 for
stable std and the pinned nightly for small std. The base is `4b392cdf`.
The changes include the descriptor and provider changes in `4aa1bc01`.
The controlled trials above show the separate effect of the duplicate folds.

| `SIZES` key | Base bytes | Measured bytes | Old cap | New cap |
| --- | ---: | ---: | ---: | ---: |
| `vis_micro_linux` | 12,711,664 | 12,005,360 | 12,332,872 | 12,041,377 |
| `vis_micro_aarch64_unknown_linux_gnu` | 10,267,752 | 9,605,368 | 9,965,704 | 9,634,185 |
| `vis_micro_x86_64_unknown_linux_gnu` | 12,713,808 | 12,008,944 | 12,334,574 | 12,044,971 |
| `vis_micro_aarch64_unknown_linux_gnu_small` | 9,273,904 | 8,645,048 | 9,005,857 | 8,670,984 |
| `vis_micro_x86_64_unknown_linux_gnu_small` | 11,497,256 | 10,879,688 | 11,146,596 | 10,912,328 |

Use the larger stable host build for the shared Linux host cap. Linux
arm64 stable host is 9,608,016 bytes. The base host builds did not
have a Git build ID. Use the larger of the small std host and two tagged
builds for each small std cap. The small std host builds are
8,644,872 bytes (arm64) and 10,879,496 bytes (x86-64). Both tags
have the same size on each architecture. Round the 0.3% margin up to
the next byte.

The small std tagged files remain 4,145,048
bytes (arm64) and 6,379,688 bytes (x86-64) above the
4,500,000-byte target. These are measured file sizes, not minimum sizes.

### macOS caps after the descriptor session change

Build the same inputs on macOS arm64 with Xcode 27.2. The explicit
builds use version `0.0.1` and the `6654a228` build ID. Run the two
x86-64 files with `--version` under Rosetta. These executable sizes do
not include distribution signatures or package files.

| `SIZES` key | Base bytes | Measured bytes | Old cap | New cap |
| --- | ---: | ---: | ---: | ---: |
| `vis_micro` | 8,083,184 | 7,949,696 | 7,973,530 | 7,973,530 |
| `vis_micro_aarch64_apple_darwin` | 8,083,120 | 7,949,680 | 7,973,513 | 7,973,513 |
| `vis_micro_aarch64_apple_darwin_small` | 7,169,248 | 7,035,888 | 7,056,980 | 7,056,980 |
| `vis_micro_x86_64_apple_darwin` | 10,517,160 | 10,331,904 | 9,101,802 | 9,101,802 |
| `vis_micro_x86_64_apple_darwin_small` | 9,583,472 | 8,821,752 | 9,052,328 | 8,848,218 |

The macOS arm64 host cap is already the measured size plus 0.3%.
The two explicit arm64 limits are within 17 bytes of that margin and
both builds pass. Do not raise those limits. The stable x86-64 build
is 1,230,102 bytes over its inherited cap. The descriptor change and
this slice do not justify an increase. Keep the stable cap unchanged.

| Platform | Small std bytes | Bytes above 4,500,000 |
| --- | ---: | ---: |
| macOS arm64 | 7,035,888 | 2,535,888 |
| macOS x86-64 | 8,821,752 | 4,321,752 |
| Linux arm64 | 8,645,048 | 4,145,048 |
| Linux x86-64 | 10,879,688 | 6,379,688 |
| Windows x64 | Not measured | Not measured |

Use the explicit macOS builds and the larger Linux tagged builds for
this comparison. No measured native build reaches the target. See the
three measured pools above for the next tests.

### Caps at the joined revision

Measure `9e86d881` before changing the caps. macOS uses Xcode 27.2.
Linux uses Ubuntu 22.04 and GCC 11.4. Use Rust 1.100.1 for stable
std and `nightly-2026-10-27` for small std. The macOS release
targets use version `0.0.1`. The Linux stable release targets use
`0.0.3-linux-check`. Use the larger measured host for the shared
Linux cap (x86-64); arm64 stable host is 9,753,344 bytes. For the
Linux small caps use the larger measured file with or without the
release stamp. The unstamped files measure 8,776,928 bytes on arm64
and 11,056,104 bytes on x86-64.

| `SIZES` key | Measured bytes | Old cap | New cap |
| --- | ---: | ---: | ---: |
| `vis_micro` | 8,066,544 | 8,074,118 | 8,090,744 |
| `vis_micro_linux` | 12,192,848 | 12,332,872 | 12,229,427 |
| `vis_micro_aarch64_apple_darwin` | 8,066,528 | 8,074,086 | 8,090,728 |
| `vis_micro_x86_64_apple_darwin` | 10,484,368 | 9,101,802 | 10,515,822 |
| `vis_micro_aarch64_unknown_linux_gnu` | 9,748,824 | 9,965,704 | 9,778,071 |
| `vis_micro_x86_64_unknown_linux_gnu` | 12,197,072 | 12,334,574 | 12,233,664 |
| `vis_micro_x86_64_pc_windows_msvc` | Not measured | 7,463,245 | 7,463,245 |
| `vis_micro_aarch64_apple_darwin_small` | 7,136,128 | 7,157,473 | 7,157,537 |
| `vis_micro_x86_64_apple_darwin_small` | 8,953,928 | 9,052,328 | 8,980,790 |
| `vis_micro_aarch64_unknown_linux_gnu_small` | 8,777,040 | 9,005,857 | 8,803,372 |
| `vis_micro_x86_64_unknown_linux_gnu_small` | 11,056,296 | 11,146,596 | 11,089,465 |

Add 0.3% to each measurement and round up. Keep an existing smaller
cap when there is no measured reason to raise it. Keep the Windows
MSVC cap: the Microsoft linker and SDK were not available, and the
Windows CI job did not run at this revision. Do not use the installed
Rust target or a GNU Windows link as a substitute for an MSVC size.

| Reason for an increase | Measurement | Decision |
| --- | --- | --- |
| LX4 reviewed loose extension access | +100,272 bytes on stable macOS arm64 host, +100,256 on the explicit stable build and +100,176 on small std in the separate LX4 test above. | Keep the approval receipts, descriptor-worker admission and jailed shell routing. |
| Perf2 digest cache and startup checks | +16,864 bytes on stable macOS arm64 micro in the separate [startup measurement](BENCH.md). The joined macOS arm64 host is 8,066,544 bytes. | Restore the 0.3% margin on all three arm64 files. The explicit stable cap increases by 16,642 bytes, the host cap by 16,626 and the small cap by 64. |
| Stale stable macOS x86-64 cap | The descriptor-session build measured 10,331,904 bytes, already 1,230,102 bytes over the 9,101,802-byte cap from `511c38be`. The joined file is 152,464 bytes larger, at 10,484,368. | Correct the inherited cap to the joined measurement plus 0.3%. This is a cap correction, not a cut. Do not assign the historical 1,230,102-byte gap to LX4 or Perf2. |

Do not add the two isolated feature measurements to estimate the size
of the join. Layout and shared code can change across builds. Both
Intel macOS files pass `--version` under Rosetta. That check does not
verify signed archives or the complete Intel runtime.

| Platform | Small std bytes at `9e86d881` | Bytes above 4,500,000 |
| --- | ---: | ---: |
| macOS arm64 | 7,136,128 | 2,636,128 |
| macOS x86-64 | 8,953,928 | 4,453,928 |
| Linux arm64 | 8,777,040 | 4,277,040 |
| Linux x86-64 | 11,056,296 | 6,556,296 |
| Windows x64 | Not measured | Not measured |

These are measured executable sizes, not minimum sizes. The stripped
Linux sizes do not include the runtime, jail or inference assets that
ship in the release archives. No measured native build reaches the
4,500,000-byte target.

### Intel macOS outliner and unwind trial

Build the joined Intel stable release with the same version and
build ID. Run the LLVM machine outliner at the final crate after
fat LTO with `-enable-machine-outliner=always` and
`-machine-outliner-reruns=4`. Keep the unwind policy unchanged.

| Intel macOS stable | Base bytes | Trial bytes | Difference |
| --- | ---: | ---: | ---: |
| Complete `vis-micro` | 10,484,368 | 10,562,440 | +78,072 |
| `__text` | 8,767,405 | 7,954,306 | -813,099 |
| `__unwind_info` | 66,224 | 240,496 | +174,272 |
| `__eh_frame` | 8,936 | 702,528 | +693,592 |
| `__gcc_except_tab` | 6,368 | 8,572 | +2,204 |

The trial passes `--version` under Rosetta. The unwind sections
more than offset the text savings. Do not use these flags in the
release. Do not remove unwind records to recover the difference.

### Bundled SQLite outliner trial

Build the same `libsqlite3-sys` 0.30.1 amalgamation with Apple
Clang 21 and `-Oz`. Use the same SQL defines, ABI and bundled
SQLite version in every build. The base object matches the object
in both macOS arm64 release target builds byte for byte.

| macOS arm64 C build | SQLite archive | Text | Compact unwind | Linked feature test |
| --- | ---: | ---: | ---: | ---: |
| Base | 1,293,712 | 607,980 | 130,304 | 901,856 |
| Four outline reruns | 1,309,456 | 606,744 | 136,512 | 909,952 |
| Four reruns, 32-byte benefit minimum | 1,158,112 | 622,416 | 80,896 | 855,280 |
| No machine outlines | 1,137,936 | 660,312 | 68,224 | 872,576 |

Each archive has the same defined public symbols. Its linked C test
uses WAL, foreign keys, a trigger, FTS5, JSON, a window function,
thread safety and the incremental blob API. All four pass. The
32-byte minimum saves 46,576 bytes in the linked feature test. It
makes the archive larger than the no-outline build but makes the
linked test smaller. Do not count unlinked object records as release
savings. The frame records for functions that remain are not
suppressed by compiler or linker flags.

Build the complete stable macOS arm64 `vis-micro` with the same
joined version and build ID. Pass `-mllvm -machine-outliner-reruns=4`
and `-mllvm -outliner-benefit-threshold=32` to the SQLite C compile
only. The linked candidate uses the same SQLite object as the
32-byte test. The rebuilt `ring` archives match byte for byte.

| macOS arm64 stable | Base bytes | Trial bytes | Difference |
| --- | ---: | ---: | ---: |
| Complete `vis-micro` | 8,066,528 | 8,064,992 | -1,536 |
| `__text` | 6,162,388 | 6,176,340 | +13,952 |
| `__unwind_info` | 78,808 | 78,696 | -112 |
| `__eh_frame` | 55,256 | 54,936 | -320 |
| `__gcc_except_tab` | 6,532 | 6,532 | 0 |

The gateway passes `--version`. The full file saves 1,536 bytes
(0.019%), not the 46,576 bytes from the linked C test. Do not add a
compiler-specific wrapper for this result. The trial did not run
the gateway store replays or measure store performance.

### Shared host provider projection trial

In `host/providers/project.rs`, use one non-inline boxed future each
for `inspect` and `inspected_definition`. Keep the lookup, cache and
callback bodies unchanged. This shares the first body across the
status, limit and model callbacks and the second across the fleet
and scoped driver paths. Each call then has an extra allocation
and an indirect poll.

Use the joined version and build ID on stable macOS arm64.

| macOS arm64 stable | Base bytes | Trial bytes | Difference |
| --- | ---: | ---: | ---: |
| Complete `vis-micro` | 8,066,528 | 8,066,544 | +16 |
| `__text` | 6,162,388 | 6,162,508 | +120 |
| `__unwind_info` | 78,808 | 78,824 | +16 |
| `__eh_frame` | 55,256 | 55,288 | +32 |
| `__gcc_except_tab` | 6,532 | 6,532 | 0 |

The trial passes `--version`. No provider is called in this test.
The shared bodies do not decrease the release size. Keep the
original futures. None of the three trials changes the native
size table above.
## SDK worker service size

These file sizes use the stripped stable macOS arm64 host builds. The
main check at `9e86d881` gives 8,066,544 bytes for `vis-micro`. The SDK
check at `ab7e855b` gives 8,099,792 bytes, an increase of 33,248 bytes.
The same SDK check gives 9,381,360 bytes for `vis`. Full adds 1,281,568
bytes to `vis-micro`, below the 3 MiB limit.

The SDK adds worker metadata, per-call scratch, bounded session event
streams, and nested and cancelled Activity. It adds no dependency.
The stream table uses at most four records. On base `382c95e6`, the
shared callback task and scratch cleanup cut 2,756 instruction bytes.
The segment sizes did not change, so the file fell from 8,083,264 to
8,083,232 bytes.

On the joined main after the size10 remeasure and the Vis 0.10.0 pin,
`vis-micro` measures 8,099,856 bytes against 8,066,560 bytes before the
SDK work: an increase of 33,296 bytes. The stable host `vis_micro` limit
is 8,124,156 bytes (8,099,856 plus 0.3%, rounded up) and the macOS arm64
release limit is 8,124,140 bytes. The other macOS and Linux limits,
stable and small standard library, increase by the same 33,296 bytes.
Those targets were not measured again after this change. The Windows
MSVC limit does not change: it has no measurement.

## Prompt cache warmer size

These file sizes use stripped stable macOS builds on base `eadf5e86`.
The host build has no version stamp. The explicit target builds use
version `0.0.1`. The warmer adds no dependency.

| Build | Base bytes | Warmer bytes | Difference |
| --- | ---: | ---: | ---: |
| Host `vis-micro` (macOS arm64) | 8,116,448 | 8,133,120 | +16,672 |
| `aarch64-apple-darwin` | 8,116,400 | 8,133,072 | +16,672 |
| `x86_64-apple-darwin` | 10,537,824 | 10,558,416 | +20,592 |

The warmer keeps a provider prompt cache alive while a turn waits on a
long tool. It adds the replay request, the timer task, the savings check
and the cost record for each warm. The base host build is already above
the old 0.3% margin: 8,116,448 bytes against a limit of 8,124,156.

| `SIZES` key | Old cap | New cap | Reason |
| --- | ---: | ---: | --- |
| `vis_micro` | 8,124,156 | 8,157,520 | 8,133,120 plus 0.3%, rounded up |
| `vis_micro_aarch64_apple_darwin` | 8,124,140 | 8,157,472 | 8,133,072 plus 0.3%, rounded up |
| `vis_micro_x86_64_apple_darwin` | 10,549,118 | 10,590,092 | 10,558,416 plus 0.3%, rounded up |
| `vis_micro_linux` | 12,262,723 | 12,283,315 | Not measured: +20,592 (x86-64 difference) |
| `vis_micro_aarch64_unknown_linux_gnu` | 9,811,367 | 9,828,039 | Not measured: +16,672 (arm64 difference) |
| `vis_micro_x86_64_unknown_linux_gnu` | 12,266,960 | 12,287,552 | Not measured: +20,592 |
| `vis_micro_aarch64_apple_darwin_small` | 7,190,833 | 7,207,505 | Not measured: +16,672 |
| `vis_micro_x86_64_apple_darwin_small` | 9,014,086 | 9,034,678 | Not measured: +20,592 |
| `vis_micro_aarch64_unknown_linux_gnu_small` | 8,836,668 | 8,853,340 | Not measured: +16,672 |
| `vis_micro_x86_64_unknown_linux_gnu_small` | 11,122,761 | 11,143,353 | Not measured: +20,592 |

The Linux targets were not built for this change. The local
`nightly-2026-10-27` toolchain has no manifest, so the small standard
library builds were not measured. The Windows MSVC limit does not
change: it has no measurement.

### JSON Schema validator

Stable stripped macOS arm64, base `3f06ac98`, same build stamp on both sides:

| Artifact | Before (bytes) | With validator (bytes) | Change |
| --- | ---: | ---: | ---: |
| `vis-micro`, with a temporary call site | 8,099,856 | 8,183,072 | +83,216 |
| Production `vis-micro`, without the call site | 8,099,856 | 8,099,856 | 0 |

The temporary call site reads a schema and answer, then calls `check_schema`
and `validate`. It is not in the repository. The native regex engine and
JSON value crate were already in the dependency graph. The linked data
includes 6,937 source bytes of meta-schema JSON and a 12,000-byte IDN table.
The CLI join saves its own size
result and must check the limits again. This change does not change `SIZES`.

### Shared prompt parts and native context

Stable Rust 1.100.1, macOS arm64, two jobs, with gateway base `250a5e38`.
The gateway shares the system message assembly and uses the existing
runtime text and tokenizer assets. It adds no external dependency.

| Artifact | Base bytes | Measured bytes | Change |
| --- | ---: | ---: | ---: |
| `vis-micro`, stable host | 8,066,544 | 8,083,168 | +16,624 |

Native growth includes named usage attribution, exact-run context writes,
and the admitted workspace marker and UTC clock fields. It is not a new
runtime, extension catalog, or compiled tokenizer vocabulary.

With the Vis 0.10.0 pin, the pre-prompt files come from gateway
`38e3df7f`. The checked branch uses gateway base `04f6fd11`, which
also has provider changes. The table above measures the prompt change
without those later changes.

| Artifact | Pre-prompt bytes (`38e3df7f`) | Checked bytes | Cap |
| --- | ---: | ---: | ---: |
| `vis-micro`, stable macOS arm64 host | 8,066,560 | 8,083,216 | 8,090,744 |

The checked host file has 7,528 bytes of space below the cap. No cap
changes in that build.

### Shared prompt join on `546a246e`

| Change | Measured stable macOS arm64 files | Cap change |
| --- | --- | --- |
| Shared prompt parts, named usage, and saved session facts | Host: 8,133,120 bytes with the cache warmer, 8,133,200 bytes after the join (+80). Explicit release: 8,133,168 bytes after the join. | Use the measured file plus 0.3%, rounded up, for `vis_micro` (8,157,600) and `vis_micro_aarch64_apple_darwin` (8,157,568). Add the measured host change of 80 bytes to the other macOS and Linux caps. Do not change the Windows cap. |

The host measurement includes the shared estimator that the provider
preflight and named usage now use. The other targets were not remeasured.

### Native guidance and retained runtime prompt sections

Stable Rust 1.100.1, macOS arm64, two jobs, with gateway base `264bbae0`.
Both builds use the same build ID. The gateway now shows the approved
linked and extension project indexes, the available Foundation guides,
and retained runtime capability text. The change shares native prompt
assembly between a turn and inspection and adds no dependency or asset.

| Artifact | Base bytes | Measured bytes | Change | Cap |
| --- | ---: | ---: | ---: | ---: |
| `vis-micro`, host build | 8,133,200 | 8,133,248 | +48 | 8,157,648 |
| `vis-micro`, explicit stable target | 8,133,168 | 8,149,744 | +16,576 | 8,174,194 |
| `vis`, host build | 9,431,296 | 9,447,856 | +16,560 | Host edition difference gate |

Only the two measured native micro caps change. Each uses the size of
its file plus 0.3%, rounded up. This run does not measure small standard
library releases or other host targets.

### Prompt guides and fork state join on `595a46dc`

| Change | Stable macOS arm64 host `vis-micro` |
| --- | ---: |
| Base `264bbae0` | 8,133,200 |
| Session fork with runtime state, alone | 8,149,840 |
| Native prompt guides and usage of the sent text, alone (explicit target) | 8,149,744 |
| Join | 8,166,432 |

Each change crosses one 16 KiB page of the Mach-O file. `vis_micro` is the
measured join plus 0.3%, rounded up: 8,190,932. The explicit macOS arm64
cap stays at 8,174,194. The full edition measures 9,464,544 bytes.

### Staged SDK and required replay receipt

Both pairs use stripped stable macOS arm64 host binaries. The first pair
keeps the pin and host configuration fixed before the layout move. It adds
four installed speech service bindings and marks the session runtime change
refusal as public. It adds no dependency, embedded model or asset.

| Artifact | `264bbae02bc4` | `c246d1e8fb77` | Change |
| --- | ---: | ---: | ---: |
| `vis-micro` | 8,133,200 | 8,133,248 | +48 |
| `vis` | 9,431,296 | 9,431,312 | +16 |

After the layout, fork state and prompt joins, compare the `ebfd9004`
host files of `ea3b11da4708`.

| Artifact | `ebfd9004` | `ea3b11da4708` | Change |
| --- | ---: | ---: | ---: |
| `vis-micro` | 8,166,432 | 8,166,464 | +32 |
| `vis` | 9,464,544 | 9,464,560 | +16 |

The host Micro file stays below its existing cap.
No cap changes for this receipt.

## Size11: prompt and fork join

### Growth from `9e86d881` to `ebfd9004`

Both stripped host builds use stable Rust 1.100.1, the arm64 macOS linker,
the same build ID and the same release flags. `bin/size-link-map --image`
assigns the text and constant bytes to their link-map owners. A function
can contain inlined code from other crates. These rows describe where the
bytes land, not how much each change would save if removed on its own.

| Owner | Before (bytes) | After (bytes) | Change |
| --- | ---: | ---: | ---: |
| `vis_gateway` | 1,138,557 | 1,189,015 | +50,458 |
| `vis_providers` | 146,445 | 155,203 | +8,758 |
| `serde_json` | 144,115 | 150,541 | +6,426 |
| `vis_model` | 76,026 | 80,953 | +4,927 |
| `vis_providers_native` | 149,558 | 153,359 | +3,801 |
| `vis_store_sqlite` | 297,395 | 300,699 | +3,304 |
| `alloc` | 383,917 | 386,829 | +2,912 |
| Shared LLVM outlines | 177,260 | 179,244 | +1,984 |
| `vis_core` | 922,289 | 923,688 | +1,399 |
| `vis_events` | 26,298 | 27,441 | +1,143 |
| `vis_engine` | 114,504 | 115,415 | +911 |
| Other text and constant owners | 4,145,365 | 4,147,818 | +2,453 |
| Outside text and constants | 344,815 | 356,227 | +11,412 |
| Complete `vis-micro` | 8,066,544 | 8,166,432 | +99,888 |

The Mach-O file uses 16 KiB segment alignment. The sizes of the sections
before alignment do not include inter-section gaps, but do include 2,552
bytes of zero fill in `__DATA` on each side.

| Mach-O measure | Before (bytes) | After (bytes) | Change |
| --- | ---: | ---: | ---: |
| `__TEXT` sections | 7,402,765 | 7,488,257 | +85,492 |
| `__DATA_CONST` sections | 458,576 | 462,520 | +3,944 |
| `__DATA` sections | 23,577 | 23,577 | 0 |
| Sum of those sections | 7,884,918 | 7,974,354 | +89,436 |
| `__TEXT,__text` alone | 6,162,392 | 6,241,660 | +79,268 |
| `__TEXT` segment | 7,421,952 | 7,503,872 | +81,920 |
| `__DATA_CONST` segment | 458,752 | 475,136 | +16,384 |
| `__DATA` segment | 32,768 | 32,768 | 0 |
| `__LINKEDIT` segment | 163,840 | 163,840 | 0 |

Representative text atoms explain the largest new paths. The table is not
additive: it does not sum constants, inlined code or all replaced symbols.

| Change | Link-map evidence (text bytes) |
| --- | --- |
| SDK stream and worker services | The nested `Bus::start` stream service is 11,496 bytes, compared with a 7,620-byte `PollFn` atom on the old path. The new outer `Bus::start` is 5,900 bytes. `LazyWorker::evaluate` adds 3,024 bytes and `Services::call` adds 1,504 bytes. |
| Session fork and checkpoint | The fork write body grows from 7,988 to 8,548 bytes. New atoms include `checkpoint::sealed` (2,380), the `publish_checkpoint` shim (2,412), `finish_fork` (2,256) and `NativeSessionHost::prepare_fork` (1,364). |
| Prompt assembly and guidance | New atoms include `Catalog::read` (2,592), `NativeSessionHost::prompt` (1,716) and the `Installed::prompt_input` shim (660). `Driver::drive` grows by 1,816 bytes. |
| Provider preflight, cache warming and usage | `ModelDriver::run` is 28,004 bytes and replaces a 27,500-byte request closure. `plan_warm` and `CacheWarmer::schedule` are 1,600 and 1,008 bytes. `ProviderRoutes::usage` grows from 2,416 to 5,284 bytes. |
| JSON Schema | `vis-micro` does not link `vis-schema` in this comparison. The configuration validator stays because the health and settings paths read configuration. |

### Native size floor at the prompt and fork join

This table assigns every byte of the stable host file at `ebfd9004` to
one named group. Generic code can land in a caller, so these numbers are
not savings estimates. The named buckets do not assign common outlines
or coalesced constants to their callers.

| Group | Stable host bytes |
| --- | ---: |
| Rust standard library, `core`, `alloc` and unwinding support | 1,528,420 |
| TLS (rustls, ring, certificate handling) | 495,785 |
| HTTP/1 and async I/O (Tokio, Hyper and transport support) | 273,251 |
| SQLite C code, bindings and store | 987,896 |
| serde and JSON | 160,961 |
| Gateway, core routes, configuration, CLI and engine | 2,365,561 |
| Provider adapters and model turn | 389,515 |
| Matchers (regular expressions, glob and substring search) | 694,822 |
| Other (tools, guest, events, shared atoms and file layout) | 1,270,221 |
| Total | 8,166,432 |

Hyper uses HTTP/1 only. The release does not link the external `h2`
crate. Its HTTP/2 push path has 3,260 named text bytes in the provider
bucket, plus inlined and shared code. Provider routes, TLS, the transport
and the store stay in the native gateway. A link-map bucket does not name
code we can safely remove.

The smallest file that passes the native micro HTTP replay in this
slice is the 7,219,584-byte macOS arm64 small-std build. The `dev` build
matches all 754 exchanges. It is still 2,719,584 bytes above the
4,500,000-byte target. This is a measured build, not a lower bound.

### Shared prompt JSON and request estimates

Stable macOS arm64 host, same build ID and flags as the attribution above.
The prompt inspection caller supplies an iterator; one body assembles the
JSON and moves each finished array. The logical and local-tokenizer
estimates share one body. Both modes use the same breakdown row builder.

| Build | File bytes | `__TEXT,__text` | Unaligned `__TEXT` + `__DATA_CONST` + `__DATA` |
| --- | ---: | ---: | ---: |
| Base `ebfd9004` | 8,166,432 | 6,241,660 | 7,974,354 |
| Shared prompt JSON | 8,166,416 | 6,240,352 | 7,972,670 |
| Shared prompt JSON and request estimates | 8,166,416 | 6,239,892 | 7,972,106 |

The first cut saves 1,684 bytes before alignment. The second saves 564
more bytes before alignment and does not change the file size. The
`vis-engine` tests pass after each cut. Neither cut adds a dependency.
The full stable host file falls from 9,464,544 to 9,464,528 bytes.

### Size limits and release targets

The macOS host build uses the `dev` version. Explicit macOS and Linux
arm64 release builds use `0.0.1`. All use the same build ID. Stable uses
Rust 1.100.1. Small uses `nightly-2026-10-27` (Rust 1.101.0) with a rebuilt
standard library. Linux arm64 uses Ubuntu 22.04 and GCC 11.4. The Intel
macOS executables report their version under Rosetta.

| Limit in `SIZES` | Measured bytes | Measured plus 0.3%, rounded up | Old limit | Limit after this slice |
| --- | ---: | ---: | ---: | ---: |
| `vis_micro` (macOS arm64 host) | 8,166,416 | 8,190,916 | 8,190,932 | 8,190,916 |
| `vis_micro_aarch64_apple_darwin` | 8,166,432 | 8,190,932 | 8,174,194 | 8,174,194 |
| `vis_micro_aarch64_apple_darwin_small` | 7,219,584 | 7,241,243 | 7,207,585 | 7,207,585 |
| `vis_micro_x86_64_apple_darwin` | 10,599,608 | 10,631,407 | 10,590,172 | 10,590,172 |
| `vis_micro_x86_64_apple_darwin_small` | 9,052,896 | 9,080,055 | 9,034,758 | 9,034,758 |
| `vis_micro_aarch64_unknown_linux_gnu` | 9,860,184 | 9,889,765 | 9,828,119 | 9,828,119 |
| `vis_micro_aarch64_unknown_linux_gnu_small` | 8,889,944 | 8,916,614 | 8,853,420 | 8,853,420 |

The explicit stable arm64 cap already gives less than 0.3% headroom.
The small arm64 build is 11,999 bytes over its cap. The Intel stable and
small builds are 9,436 and 18,138 bytes over their caps. The stable Intel
file at `ebfd9004` was 10,603,704 bytes with the same build stamp, already
13,532 bytes over the cap. This slice cuts it by 4,096 bytes. The two Linux
arm64 builds report their version and exceed their caps by 32,065 bytes
(stable) and 36,524 bytes (small). Do not raise these limits. The shared
Linux host cap stays unchanged: Linux x86-64 was not measured with the
release toolchain. Windows executable sizes were not measured.

## macOS arm64 release gate after the layout change

`bin/release` uses the pinned small standard library. The
stripped `vis-micro` build at `e3cfea09` was 7,219,584 bytes. Applying the
stable source path remap to the small build did not change its size.

A later package fix was measured. The native executables are 7,219,568 and 8,451,312 bytes. The micro archive is 26.05% smaller
than the earlier archive: the native session worker replaces the earlier
worker payload. This is mainly an archive payload change, not a gateway code saving.
The receipt lists fresh installed bytes separately from compressed bytes.

## Linux arm64 measurements after the layout change

On Ubuntu 22.04 with GCC 11.4, glibc 2.35 and the pinned small standard
library, the native check at `f47958ea` measured 8,890,808 bytes for
`vis-micro` and 10,432,312 bytes for `vis`. The stamped micro build at
`6eb4e5df` measured 8,890,872 bytes.

On the same host after the move to base `fb088196`, the native check at
`1d9bff9a` measured 8,903,768 bytes for `vis-micro`. The release builds
with versions `0.0.1-linux-check` and `0.0.2-linux-check` both measured
8,903,896 bytes. These measurements do not set a size limit.
### Installed worker state and SDK Bash refusals

The `525bb985111b` build measures stripped
stable macOS arm64 host builds. The slice adds an installed-package state
directory and its jail mount, a typed missing Bash working directory error,
and exact public Bash refusals. It adds no dependency, model or asset.

| Artifact | `bad3686d` | `525bb985111b` | Change |
| --- | ---: | ---: | ---: |
| `vis-micro` | 8,166,544 | 8,183,088 | +16,544 |
| `vis` | Not verified | 9,481,200 | — |

The linked Micro change is about one 16 KiB page. This is the size change
for the slice, not a byte attribution to a single function. The measured
host Micro stayed below its cap at that revision.

### SDK service retest after the main join

The `e8319fdc86fc` build measures stripped
stable macOS arm64 host files. The new base has other host and web changes.
The difference between these columns is not the size of this slice alone.

| Artifact | `525bb985111b` | `e8319fdc86fc` |
| --- | ---: | ---: |
| `vis-micro` | 8,183,088 | 8,249,888 |
| `vis` | 9,481,200 | 9,548,000 |

No cap changes for this retest.
### Linux sizes in the rootless Ubuntu proof

The rootless Podman size proof uses Ubuntu 22.04
(glibc 2.35), Rust 1.100.1, and `nightly-2026-10-27` for small std.
Both runs use `VIS_VERSION=0.0.1` and build ID `da75e66a`. The gateway
source and dependency pins are unchanged from `bad3686d`. These files
exclude the runtime, jail and inference sidecars.

| Former `SIZES` key | Measured file | File bytes | Old cap | Historical proof cap |
| --- | --- | ---: | ---: | ---: |
| `vis_micro_linux` | `target/release/vis-micro` (x64) | 12,347,536 | 12,283,395 | 12,384,579 |
| `vis_micro_aarch64_unknown_linux_gnu` | `target/aarch64-unknown-linux-gnu/release/vis-micro` (stable) | 9,873,136 | 9,828,119 | 9,902,756 |
| `vis_micro_x86_64_unknown_linux_gnu` | `target/x86_64-unknown-linux-gnu/release/vis-micro` (stable) | 12,348,528 | 12,287,632 | 12,385,574 |
| `vis_micro_aarch64_unknown_linux_gnu_small` | `target/aarch64-unknown-linux-gnu/release/vis-micro` (small) | 8,899,144 | 8,853,420 | 8,925,842 |
| `vis_micro_x86_64_unknown_linux_gnu_small` | `target/x86_64-unknown-linux-gnu/release/vis-micro` (small) | 11,210,632 | 11,143,433 | 11,244,264 |

The arm64 host file was 9,875,392 bytes. The historical Linux proof used
the larger host file for the shared cap and added a 0.3% margin, rounded
up, to each measured value. The later `32ba7837` policy removes all
Micro limits. This table records the proof inputs; it does not set caps.

| Cargo release build | ARM64 | x64 under Rosetta |
| --- | ---: | ---: |
| Host stable | 2m 49s | 8m 39s |
| Explicit-target stable | 3m 40s | 6m 11s |
| Explicit-target small | 2m 16s | 7m 26s |

These are Cargo elapsed times on the shared machine, not a CPU benchmark.
The arm64 small run reuses a release cache. Both targets use the arm64
VM kernel, so the x64 run does not qualify a native x64 kernel or measure
native x64 performance. See the [Podman receipt](receipts/linux-podman.md).
