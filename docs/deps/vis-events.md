# vis-events dependencies

| Dependency | Use | Size cost |
|---|---|---|
| `futures-core` | Byte streams | Already in `vis-gateway-core` |
| `serde` | Read one field of a journal row without the rest | Already in `vis-gateway-core` |
| `serde_json` | Wire payload values | Already in `vis-gateway-core` |
| `vis-codec` | Canonical JSON and SSE frames | Shared workspace codec |
| `vis-testkit` | Contract checks | None in release |
| `rustix` | Unix journal file lock (`native`) | One lock call, unmeasured alone |
| `tokio` | Journal queue, receipts and blocking file I/O (`native`) | Same runtime as the gateway |

The `native` file adapter uses this crate’s journal port and NDJSON codec.
