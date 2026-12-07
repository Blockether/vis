# Tools dependencies

| Dependency | Use | Size cost |
|---|---|---|
| `serde_json` | Callback values; with `arbitrary_precision` for integers above `u64` | Already linked. The feature adds number parsing for large JSON integers. |
| `vis-core` | Clock and random ports | Workspace code. The native gateway already links the crate. |
| `vis-guest` | Shared host argument and result envelopes | Workspace code. The native gateway already links the crate. |
| `base64` | Attachment byte envelopes | Small table and codec; already locked. |
| `regex-automata` | Smart-case content tests and glob predicates with the same Unicode and UTF-8 rules | Already linked through `regex` and `globset`; direct calls remove part of the production wrapper. See `docs/SIZE.md`. |
| `regex-syntax` | Escape literal glob characters | Already linked through `regex-automata`; no new resolved package. |
| `vis-testkit` | Replay shared fixtures | None in releases. |
| `rustix` | Open and check paths relative to file descriptors; signal private process groups; poll the local bridge and set terminal modes | It uses `bitflags`, `errno` and `libc` on macOS and can use `linux-raw-sys` on Linux. |
| `fff-search` | The file index of each workspace: walk with the Git ignore rules, file watcher, fuzzy file names with frecency, and the content prefilter of `grep`. It brings `fff-grep` and `fff-query-parser`. | Pinned by Git revision to the Blockether fork (`https://github.com/Blockether/fff`, branch `blockether/main`), built with `default-features = false, features = ["ripgrep"]`: the ripgrep walker and no Git backend. It adds `notify`, `heed` with LMDB (the frecency history), `neo_frizbee`, `rayon` and the tracing stack. |

## Native search

The workspace index lives in the process and all sessions of the workspace share it. A session
start or a new session starts the scan in the background. `grep` asks the index for the files that
can match and then tests each line with its own matcher, so the reply format and the policy checks
do not change. `ls` uses the stateless `list_directory_with` of the fork. Upstream FFF is the work
of Dmitriy Kovalenko and its contributors, under the MIT license. The fork README lists what the
fork adds.
