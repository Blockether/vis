# vis-jail-native dependencies

| Name | Reason | Wasm state | Size cost |
| --- | --- | --- | --- |
| libc | Load the jail C ABI, own process pipes, and open files by directory descriptor. | Native only. | System calls only. |
| vis-policy | Plan file access and jail profiles. | Supported. | Shared Rust policy code. |
| serde | Decode library capabilities. | Shared. | Derive macros are build-only. |
| serde_json | Check library capability JSON. | Shared. | No native library. |
| sha2 | Verify the staged jail library against the release. | Shared. | Shared SHA-256 code. |
| vis-guest-native | Share process ownership on Unix and Windows x64. | Native only. | Shared worker driver. |
| vis-guest (test only) | Run a real worker block. | Host tests only. | None in releases. |
| libvisjail (host artifact) | Apply Seatbelt, embedded bubblewrap or Windows LPAC before launch. | Native only. | Existing pinned artifacts. The Windows DLL is 183,808 bytes and its helper is 110,592 bytes. |
| vis-testkit (test only) | Load the session descriptor fixture. | Host tests only. | None in releases. |
