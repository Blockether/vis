# Tools dependencies

| Dependency | Use | Size cost |
|---|---|---|
| `libc` | Run declared launch steps (umask, nice, limits, signals) in the host shell child before exec. | Already in the gateway; no new crate. |
| `similar` | Compute edit hunks from in-memory text without Git. | One Rust crate with no extra dependencies. |
| `serde` | Typed shell results, tool options and attachment facts | Already in the gateway; adds only the codecs of the types in use. |
| `serde_json` | Callback values and integers above `u64`. Activity data needs `native` | The gateway already links it. |
| `vis-codec` | UTF-16 name order for listings and search. Worker chunks, streamed seal checks and the jail library digest | Already in the gateway. |
| `vis-contract` | Typed language results for Activity presentation | Already in the gateway; no new dependencies. |
| `vis-gateway-core` | Clock and random ports. SDK shell route port needs `native` | The gateway already links it. |
| `memchr` | Count line breaks and find edit matches in UTF-8 files. | Already in the gateway through regex-automata. No new transitive crates. |
| `regex-automata` | Smart-case content and glob tests with shared Unicode and UTF-8 rules | Shared through `regex` and `globset`. Direct calls trim wrapper code |
| `regex-syntax` | Escape literal glob characters | Shared through `regex-automata` |
| `vis-testkit` | Replay shared fixtures. Turn checks against contract schemas and fixtures need `native` | None in releases. |
| `rustix` | The filesystem and the end of a process (kqueue, pidfd), descriptor-relative paths, process group signals, bridge polling and terminal modes (`native`) | `bitflags`, `errno` and `libc` on macOS, optional `linux-raw-sys` on Linux |
| `neo_frizbee` | Vendored fuzzy matcher for `fff-search`. Share three ARM64 kernels across matcher variants. | 519,032 to 109,564 bytes of linked code on Apple Silicon. |
| `fff-search` | Session root index (`native`): Git ignore rules, watcher, fuzzy names with frecency and `grep` prefilter. Includes `fff-grep` and `fff-query-parser` | Pinned to Blockether’s `blockether/main` at `https://github.com/Blockether/fff`. `default-features = false, features = ["ripgrep"]` uses the ripgrep walker with Git backend off. Adds `notify`, `heed` with LMDB (frecency), `neo_frizbee`, `rayon` and tracing |
| `notify-debouncer-full` | Batch file events for `fff-search` and sleep when idle. | Replaces `fff-notify-debouncer-full` one for one. On Windows, `notify` also pulls in version 0.101 of `windows-sys` and `windows-link` alongside older versions. |
| `uds_windows` | Local Windows bridge sockets (`native`) | The worker already uses it on Windows. |
| `windows-sys` | Windows file, process and terminal APIs, watch of package trees (`native`) | Shared Windows API bindings. |
| `vis-engine` | Turn tool and run ports (`native`) | The gateway already links it. |
| `vis-policy` | File and process policy and jail profiles (`native`) | The gateway already links it. |
| `semver` | Order runtime releases by SemVer precedence (`native`) | Already in vis-agent. No new transitive crates. |
| `tempfile` (test only) | Remove package review fixtures on test exit | None in releases. |
| `libvisjail` (host artifact) | Seatbelt, Linux namespaces or Landlock or Windows LPAC before launch | Pinned artifacts. Windows x64 DLL 196,608 bytes, helper 143,360 bytes |

## Native search

Sessions share one in-process index per session root and start scans in the background. `grep` prefilters files with the index, then matches lines with its own matcher and uses the existing response format and policy checks. `ls` uses the fork’s stateless `list_directory_with`. FFF is MIT-licensed by Dmitriy Kovalenko and contributors. [Fork changes](https://github.com/Blockether/fff).

## Workers and the jail

- `vis_tools::worker`: the port and the framing of extension workers. `worker::host` (`native`) runs installed runtime packages.
- `vis_tools::jail` (`native`): the process and file jail. It has no unconfined fallback.

Runtime packages supply guest interpreters as separate release artifacts.
