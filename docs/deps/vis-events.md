# vis-events dependencies

| Dependency | Use | Size cost |
|---|---|---|
| `futures-core` | The byte stream interface | Already in `vis-core` |
| `serde_json` | Wire payload values | Already in `vis-core` |
| `vis-codec` | Canonical JSON and SSE frames | Shared workspace codec |
| `vis-testkit` | Contract checks | None in release |
| `rustix` | Lock journal files on Unix (only with the `native` feature) | One lock call. The size cost has no separate measurement. |
| `tokio` | Queue journal writes, send receipts and run blocking file operations (only with the `native` feature) | Same runtime as the gateway |

With the `native` feature, the file adapter uses the journal port and NDJSON encoding in this crate.
