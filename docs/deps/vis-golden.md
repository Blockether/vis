# Dependencies for `vis-golden`

This test tool is native only. It is not a dependency of any gateway release.

| Dependency | Use | Wasm state | Size cost |
| --- | --- | --- | --- |
| `serde` with `derive` | Read and write the exchange, request and plan types. | Library is wasm-safe; derives run on the build host. | Derives increase build time; no cost in either Vis release. |
| `serde_json` with `float_roundtrip` | Read and compare JSON bodies and write fixtures. The feature keeps decimals stable across record and replay. | Library is wasm-safe; this tool uses native I/O. | JSON parser and serializer in this tool only; no cost in either Vis release. |
| `base64` | Read binary request bodies from fixture text. | Library is wasm-safe; the recorder is native only. | No cost in either Vis release. |
| `sha2` | Check the joined SDK fixture digest. | The recorder is native only. | No cost in either Vis release. |
