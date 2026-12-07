# vis-inference-catalog dependencies

| Dependency | Use | Wasm | Size cost |
| --- | --- | --- | --- |
| `serde_json` | Read the pinned speech and decision catalogs | Yes | Already in both cores; the catalog data only enters full hosts |
| `vis-codec` | Verify chunks of a model against its pin | Yes | Uses the same SHA-256 code as the gateway core |
