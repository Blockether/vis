# Tools dependencies

| Dependency | Use | Wasm | Size cost |
|---|---|---|---|
| `serde_json` | Callback values; with `arbitrary_precision` for integers above `u64` | Yes | Already linked. The feature adds number parsing for large JSON integers. |
| `vis-core` | Clock and random ports | Yes | Workspace code. The native gateway already links the crate. |
| `vis-guest` | Shared host argument and result envelopes | Yes | Workspace code. The native gateway already links the crate. |
| `base64` | Attachment byte envelopes | Yes | Small table and codec; already locked. |
| `regex-automata` | Smart-case content tests and glob predicates with the same Unicode and UTF-8 rules | Yes | Already linked through `regex` and `globset`; direct calls remove part of the production wrapper. See `docs/SIZE.md`. |
| `regex-syntax` | Escape literal glob characters | Yes | Already linked through `regex-automata`; no new resolved package. |
| `vis-testkit` | Replay shared fixtures | Tests only | None in releases. |
| `rustix` | Open and check paths relative to file descriptors; signal private process groups; poll the local bridge and set terminal modes | Native Unix only | Included in the probe below. It uses `bitflags`, `errno` and `libc` on macOS and can use `linux-raw-sys` on Linux. |
| `ignore` | Parse per-directory ignore rules, with checked reads from the file port | Native Unix only | Included in the probe below. Uses the already locked regex stack and `globset`/`bstr`; the package also depends on `log`, `same-file`, `walkdir` and `crossbeam` (not used by the adapter). |

## Native search size

A stripped arm64 macOS release probe with the dispatcher, native files, native
search, and one grep call was 1,383,232 bytes. A stripped argument and print
probe built with the same profile was 286,048 bytes. The 1,097,184-byte
difference includes tools code, regex, JSON and native adapters. It is not
the increase in either gateway binary. The local Homebrew `rg` 15.1.0 binary
is 6,190,144 bytes, before its shared libraries.

Use a file descriptor walk rather than a second executable. The walk calls
live policy on each directory and file; the `ignore` parser supplies rule
matching only. This adapter does not replace the pinned FFF index, ranking or
full ignore configuration. The `Search` port supports a separate FFF adapter.
