# vis-guest-native dependencies

| Name | Reason | Size cost |
| --- | --- | --- |
| vis-codec | Worker chunks and streamed seal checks | Shared with both editions. |
| vis-guest | Worker frames and block results | Shared frame code. |
| serde | Typed descriptor and worker values | Shared with `vis-guest`. |
| serde_json | Descriptor and worker JSON | Shared with `vis-guest`. |
| vis-testkit (test only) | Check package fixtures against the descriptor schema | None in releases. |
| rustix | Check the open runtime directory’s filesystem before using change times | Shared. [Measurements](../BENCH.md) |
| windows-sys | Watch verified Windows package trees (`ReadDirectoryChangesW`) | Shared bindings only |
| libc | Unix socket ownership, private temp directories and listener polling | Types and system calls only |

Runtime packages supply guest interpreters as separate release artifacts.
