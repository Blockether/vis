# vis-guest dependencies

| Name | Reason | Size cost |
| --- | --- | --- |
| serde | Typed guest frames, descriptors and worker values | Build-only derives, shared runtime code |
| serde_json | JSON Lines, descriptor JSON and JSON text in Python replies | Shared JSON code only |
| vis-testkit (test only) | Contract checks for descriptors and frames | None in releases. |
| vis-codec (`native`) | Worker chunks and streamed seal checks | Shared with both editions. |
| rustix (`native`) | Check the open runtime directory’s filesystem before using change times | Shared. [Measurements](../BENCH.md) |
| windows-sys (`native`) | Watch verified Windows package trees (`ReadDirectoryChangesW`) | Shared bindings only |
| uds_windows (`native`) | Local Windows worker sockets | Shared with `vis-tools`. |
| libc (`native`) | Unix socket ownership, private temp directories and listener polling | Types and system calls only |

The default build has no system calls. The `native` feature adds the module `vis_guest::native`: installed runtime packages and their worker processes. Runtime packages supply guest interpreters as separate release artifacts.
