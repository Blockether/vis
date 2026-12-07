# vis-inference-native dependencies

| Dependency | Use | Wasm | Size cost |
| --- | --- | --- | --- |
| `vis-core` | Implement the inference port and its typed refusals | Core only | Shared with micro; no inference edge in core |
| `vis-inference-catalog` | Read model pins and verify downloaded bytes | Yes | Full hosts only; moves the existing catalog data |
| `vis-inference-ffi` | Narrow Sherpa and ONNX Runtime interface | No | Full only; see its dependency record |
| `vis-inference-laya` | Prepare graph inputs and read Laya graph replies | Yes | Moves native full behavior |
| `serde_json` | Read model records and write route values | Yes | Shared with micro |
| `futures-util` | Readable speech job updates | Yes | Already in the gateway closure |
| `getrandom` | Private work IDs | Host only here | Shared with micro |
| `tokio` | Run C calls, asset installation and upload file writes outside the HTTP event loop | Host only | No Tokio networking feature added by this crate |
| `tokenizers` with `fancy-regex` | Read the exact Laya tokenizer and encode text without adding special tokens | No | Full only; it does not enter the browser or micro |

The full macOS arm64 executable adds 1,743,904 bytes over micro, including this crate, its dependencies and the media commands. The separate cost of each dependency was not measured. The micro executable and browser boot sizes did not change.

The first release uses host `curl` and `tar` for speech model downloads and `unzip` for decision archives. The full runtime does not need these programs to use installed models. Download bytes are public and pinned, and shell commands and credentials are not used in the downloader.
