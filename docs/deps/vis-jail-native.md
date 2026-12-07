# vis-jail-native dependencies

| Name | Reason | Size cost |
| --- | --- | --- |
| libc | Load the jail C ABI, own process pipes, and open files by directory descriptor. | System calls only. |
| vis-policy | Plan file access and jail profiles. | Shared Rust policy code. |
| serde | Decode library capabilities. | Derive macros are build-only. |
| serde_json | Check library capability JSON. | No native library. |
| sha2 | Verify the staged jail library against the release. | Shared SHA-256 code. |
| vis-guest-native | Share process ownership on Unix and Windows x64. | Shared worker driver. |
| vis-guest (test only) | Run a real worker block. | None in releases. |
| libvisjail (host artifact) | Apply Seatbelt, embedded bubblewrap or Windows LPAC before launch. | Existing pinned artifacts. The Windows DLL is 183,808 bytes and its helper is 110,592 bytes. |
| vis-testkit (test only) | Load the session descriptor fixture. | None in releases. |
