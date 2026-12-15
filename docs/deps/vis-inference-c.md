# vis-inference-c dependencies

This crate builds the C speech engine in `c/` and the ZONOS3-Mini engine in `zonos/` (C++ on a CPU-only
ggml) into the binary. These engines need no sidecar library.

| Dependency | Use | Size cost |
| --- | --- | --- |
| `cc` (build only) | Compile `c/src` and one kernel table per instruction set | None at run time; the engine adds about 300 KB |
| `cmake` (build only) | Build `zonos/` and its static ggml | None at run time; ZONOS3 and ggml add a few MB |

The engine is based on [tstt](https://github.com/spelabs-ai/tstt) by SPE Labs (MIT); see `NOTICE`.
`zonos/` comes from Zyphra's ZONOS3 ggml server (MIT) and ggml (MIT); see `zonos/LICENSE-*`.

## ONNX Runtime

This crate owns sidecar C calls and loads model libraries at runtime.

| Dependency | Use | Size cost |
| --- | --- | --- |
| `libloading` | Open pinned ONNX Runtime by absolute path and check its version | Shared with `ort` |
| `ort` with `load-dynamic` and `api-24` | Load ONNX Runtime and run the decision graph | `download-binaries`, `copy-dylibs` and static runtime are off |

Both count toward Full’s 1,743,904-byte increase on macOS arm64. [Separate sidecar sizes](../subsystems/inference.md#release-checks).

`packaging/inference.json` pins the archives. `bin/stage-inference` stages them outside Git and writes a file manifest.
