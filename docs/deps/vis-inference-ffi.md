# vis-inference-ffi dependencies

This crate owns sidecar C calls and loads model libraries at runtime.

| Dependency | Use | Size cost |
| --- | --- | --- |
| `libloading` | Open pinned Sherpa C API by absolute path and check both runtime versions | Full only, shared with `ort` |
| `ort` with `load-dynamic` and `api-24` | Load ONNX Runtime and run the decision graph | Full only. `download-binaries`, `copy-dylibs` and static runtime are off |

Both count toward Full’s 1,743,904-byte increase on macOS arm64. [Separate sidecar sizes](../subsystems/inference.md#release-checks).

`packaging/inference.json` pins the archives. `bin/stage-inference` stages them outside Git and writes a file manifest.
