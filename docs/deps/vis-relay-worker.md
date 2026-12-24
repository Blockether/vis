# vis-relay-worker dependencies

| Crate | Why | Size cost |
| --- | --- | --- |
| `vis-relay-core` | Shared delivery logic | Included in the 325 KiB release Wasm module |
| `serde_json` | Encode the Worker boundary | Shared with core |
| `wasm-bindgen`, `js-sys`, `wasm-bindgen-futures` | Typed arrays and promises for Worker I/O | Part of that module plus about 17 KiB of JS glue |
| `oxlint` | Lint the Worker code and its tests | Development only. It replaces 104 ESLint packages |
