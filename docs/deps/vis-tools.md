# Tools dependencies

| Dependency | Use | Size cost |
|---|---|---|
| `serde_json` | Parse callback values and integers above `u64`. Use for Activity data only with the `native` feature. | The gateway already links it. |
| `vis-core` | Supply clock and random ports. Use the SDK shell route port only with the `native` feature. | The gateway already links it. |
| `vis-guest` | Share host arguments and results. Use the worker port only with the `native` feature. | The gateway already links it. |
| `base64` | Encode attachment bytes. Encode SDK bytes and images only with the `native` feature. | Small table and codec. |
| `regex-automata` | Smart-case content tests and glob predicates with the same Unicode and UTF-8 rules | Already linked through `regex` and `globset`; direct calls remove part of the production wrapper. See `docs/SIZE.md`. |
| `regex-syntax` | Escape literal glob characters | Already linked through `regex-automata`; no new resolved package. |
| `vis-testkit` | Replay shared fixtures. Check the turn test against contract schemas and fixtures only with the `native` feature. | None in releases. |
| `rustix` | Open and check paths relative to file descriptors. Signal process groups, poll the bridge and set terminal modes. Use only with the `native` feature. | It uses `bitflags`, `errno` and `libc` on macOS and can use `linux-raw-sys` on Linux. |
| `fff-search` | Only with the `native` feature: the file index of each workspace: walk with the Git ignore rules, file watcher, fuzzy file names with frecency, and the content prefilter of `grep`. It brings `fff-grep` and `fff-query-parser`. | Pinned by Git revision to the Blockether fork (`https://github.com/Blockether/fff`, branch `blockether/main`), built with `default-features = false, features = ["ripgrep"]`: the ripgrep walker and no Git backend. It adds `notify`, `heed` with LMDB (the frecency history), `neo_frizbee`, `rayon` and the tracing stack. |
| `uds_windows` | Open local bridge sockets on Windows only with the `native` feature. | The worker already uses it on Windows. |
| `windows-sys` | Call Windows APIs for files, processes and the terminal only with the `native` feature. | Shared Windows API bindings. |
| `vis-engine` | Use turn tool and run ports only with the `native` feature. | The gateway already links it. |
| `vis-guest-native` | Verify the callback peer only with the `native` feature. | The gateway already links it. |
| `vis-jail-native` | Check files and launch confined workers only with the `native` feature. | Loads the staged jail library. |
| `vis-policy` | Apply file and process policy only with the `native` feature. | The gateway already links it. |
| `vis-providers` (test) | Script the provider and build the canonical request for the turn test only with the `native` feature. | None in releases. |

## Native search

The workspace index lives in the process and all sessions of the workspace share it. A session
start or a new session starts the scan in the background. `grep` asks the index for the files that
can match and then tests each line with its own matcher, so the reply format and the policy checks
do not change. `ls` uses the stateless `list_directory_with` of the fork. Upstream FFF is the work
of Dmitriy Kovalenko and its contributors, under the MIT license. The fork README lists what the
fork adds.
