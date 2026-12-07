# vis-events dependencies

| Dependency | Use | Wasm | Size cost |
|---|---|---|---|
| `futures-core` | The byte stream interface | Yes, no default features | Already in `vis-core` |
| `serde_json` | Wire payload values | Yes | Already in `vis-core` |
| `vis-codec` | Canonical JSON and SSE frames | Yes | Shared workspace codec |
| `vis-testkit` | Contract checks | Tests only | None in release |
