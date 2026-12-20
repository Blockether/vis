# vis-inference-ffi dependencies

| Dependency | Use | Size cost |
| --- | --- | --- |
| `vis-inference` | Shared Transcriber, model checks and CLI result format | Includes the 938,013-byte language model. The host supplies the separate GigaAM and FireRedVAD weights. |
| `vis-inference-c` | WAV reader and PCM sample limit | Already linked through `vis-inference` |
| `serde_json` | Return UTF-8 results and errors through the C ABI | Already linked through `vis-inference` |

See the [package sizes and native tests](../../crates/gateway/vis-inference-ffi/README.md). CMake builds ZONOS3 as part of the existing backend. The mobile link excludes it.
