# Dependencies for `vis-golden`

This test tool is native only. It is not a dependency of any gateway release.

| Dependency | Use | Size cost |
| --- | --- | --- |
| `serde` with `derive` | Read and write the exchange, request and plan types. | Derives increase build time; no cost in either Vis release. |
| `serde_json` with `float_roundtrip` | Read and compare JSON bodies and write fixtures. The feature keeps decimals stable across record and replay. | JSON parser and serializer in this tool only; no cost in either Vis release. |
| `base64` | Read binary request bodies from fixture text. | No cost in either Vis release. |
| `sha2` | Check the joined SDK fixture digest. | No cost in either Vis release. |
