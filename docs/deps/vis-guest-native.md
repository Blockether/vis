# vis-guest-native dependencies

| Name | Reason | Size cost |
| --- | --- | --- |
| vis-codec | Encode worker chunks and verify streamed seals. | Shared with both editions. |
| vis-guest | Use the shared worker wire and block results. | Shared frame code. |
| serde | Decode descriptor and worker values into typed results. | Shared with `vis-guest`. |
| serde_json | Encode and decode descriptor and worker JSON. | Shared with `vis-guest`. |
| vis-testkit (test only) | Check package fixtures against the runtime descriptor schema. | None in releases. |
| rustix | Identify the filesystem of an opened runtime directory before using change times. | Shares the existing crate. See [the benchmark](../BENCH.md). |
| windows-sys | Windows only: watch a verified package tree for changes (`ReadDirectoryChangesW`). | Binding crate only; shared with other crates. |
| libc | Validate Unix socket ownership, create private temporary directories and poll the listener. | Types and system calls; no bundled C library. |

The gateway does not link to a guest interpreter. Runtime packages are separate release artifacts.
