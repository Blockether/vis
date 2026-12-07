# vis-inference-ffi dependencies

This crate has the only sidecar C calls. It does not link a native model library.

| Dependency | Use | Wasm | Size cost |
| --- | --- | --- | --- |
| `libloading` | Open the pinned Sherpa C API by an absolute path, and check both runtime versions | No | Full executable only; also used by `ort` |
| `ort` with `load-dynamic` and `api-24` | Load ONNX Runtime and run the decision graph | No | Full executable only. No `download-binaries`, `copy-dylibs`, or static runtime |

These two dependencies are part of the 1,743,904-byte increase of the full macOS arm64 executable. See the [staged library sizes](../subsystems/inference.md#release-checks) for the separate runtime files.

`packaging/inference.json` pins the sidecar archives. `bin/stage-inference` writes a file manifest after it prepares them. No library is in Git.
