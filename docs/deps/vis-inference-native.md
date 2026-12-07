# vis-inference-native dependencies

| Dependency | Use | Size cost |
| --- | --- | --- |
| `vis-core` | Implement the inference port and its typed refusals | Shared with micro; no inference edge in core |
| `vis-codec` | Verify chunks of a model against its pin | Uses the same SHA-256 code as the gateway core |
| `vis-inference-ffi` | Narrow Sherpa and ONNX Runtime interface | Full only; see its dependency record |
| `serde_json` | Read model records and write route values | Shared with micro |
| `futures-util` | Readable speech job updates | Already in the gateway closure |
| `getrandom` | Private work IDs | Shared with micro |
| `tokio` | Run C calls, asset installation and upload file writes outside the HTTP event loop | No Tokio networking feature added by this crate |
| `libc` (macOS only) | Read the kernel memory pressure level, so that idle voice models unload before the system swaps | Already in the full closure through Tokio and the gateway |
| `tokenizers` with `fancy-regex` | Read the exact Laya tokenizer and encode text without adding special tokens | Full only; it does not enter micro |

The full macOS arm64 executable adds 1,743,904 bytes over micro, including this crate, its dependencies and the media commands. The separate cost of each dependency was not measured. The micro executable size did not change.

The first release uses host `curl` and `tar` for speech model downloads and `unzip` for decision archives. The full runtime does not need these programs to use installed models. Download bytes are public and pinned, and shell commands and credentials are not used in the downloader.
