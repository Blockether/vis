# vis-guest dependencies

| Name | Reason | Size cost |
| --- | --- | --- |
| semver (`native`) | Order runtime releases by SemVer precedence. | Already in vis-agent. No new transitive crates. |
| memchr | Count line breaks and find edit matches in UTF-8 files. | Already in the gateway through regex-automata. No new transitive crates. |
| serde | Typed guest frames, descriptors, worker values and jail capabilities | Build-only derives, shared runtime code |
| serde_json | JSON Lines, descriptor JSON, capability JSON and JSON text in Python replies | Shared JSON code only |
| tempfile (test only) | Remove package review fixtures on test exit | None in releases. |
| vis-testkit (test only) | Contract checks for descriptors and frames. Load the session descriptor fixture | None in releases. |
| vis-codec (`native`) | Worker chunks, streamed seal checks and the staged jail library digest | Already linked by the gateway. |
| vis-policy (`native`) | File access and jail profiles | Shared Rust policy code. |
| rustix (`native`) | Check the open runtime directory’s filesystem before using change times. Wait for the end of a process (kqueue, pidfd) | Shared. |
| windows-sys (`native`) | Watch verified Windows package trees (`ReadDirectoryChangesW`) and Windows jail file access | Shared bindings only |
| uds_windows (`native`) | Local Windows worker sockets | Shared with `vis-tools`. |
| libc (`native`) | Unix socket ownership, private temp directories, listener polling, jail C ABI, process pipes and directory-relative opens | Types and system calls only |
| libvisjail (host artifact) | Seatbelt, Linux namespaces or Landlock or Windows LPAC before launch | Pinned artifacts. Windows x64 DLL 196,608 bytes, helper 143,360 bytes |

The default build has no system calls. The `native` feature adds two modules:

- `vis_guest::native`: installed runtime packages and their worker processes.
- `vis_guest::jail`: the process and file jail. It has no unconfined fallback.

Runtime packages supply guest interpreters as separate release artifacts.
