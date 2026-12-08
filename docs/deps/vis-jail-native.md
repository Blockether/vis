# vis-jail-native dependencies

| Name | Reason | Size cost |
| --- | --- | --- |
| libc | Jail C ABI, process pipes and directory-relative opens | System calls only. |
| vis-policy | File access and jail profiles | Shared Rust policy code. |
| serde | Decode capabilities | Derive macros are build-only. |
| serde_json | Check capability JSON | No native library. |
| sha2 | Verify the staged jail library | Shared SHA-256 code. |
| vis-guest (`native`) | Shared process ownership on Unix and Windows x64 | Shared worker driver. |
| vis-guest (test only) | Run a real worker block. | None in releases. |
| libvisjail (host artifact) | Seatbelt, embedded bubblewrap or Windows LPAC before launch | Pinned artifacts. Windows DLL 183,808 bytes, helper 110,592 bytes |
| vis-testkit (test only) | Load the session descriptor fixture. | None in releases. |
