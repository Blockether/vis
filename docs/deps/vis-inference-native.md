# vis-inference-native dependencies

| Dependency | Use | Size cost |
| --- | --- | --- |
| `vis-core` | Inference port and typed refusals | Shared with Micro. Core has no inference dependency |
| `vis-codec` | Verify chunks of a model against its pin | Shared gateway SHA-256 |
| `vis-inference-ffi` | Narrow Sherpa and ONNX Runtime interface | Full only. [Size](vis-inference-ffi.md) |
| `serde_json` | Read model records and write route values | Shared with micro |
| `futures-util` | Readable speech job updates | Already linked |
| `getrandom` | Private work IDs | Shared with micro |
| `tokio` | Move C calls, asset installs and upload writes off the HTTP loop | Adds no Tokio networking feature |
| `libc` (macOS only) | Read memory pressure to unload idle voice models before swap | Already linked by Tokio and the gateway |
| `tokenizers` with `fancy-regex` | Use the exact Laya tokenizer without adding special tokens | Full only |

Full adds 1,743,904 bytes on macOS arm64 for this crate, its dependencies and media commands together. Micro is unchanged.

Downloads use host `curl` and `tar` for speech models and `unzip` for decision archives. Downloads are public and pinned, without shell evaluation or credentials. Installed models run without these tools.
