# vis-events-native dependencies

| Dependency | Use | Size cost |
|---|---|---|
| `rustix` | POSIX record lock on the journal lock files | One lock call in the native link; exact size not measured |
| `tokio` | Journal queue, receipts and blocking file work | Same runtime as the gateway |
| `vis-events` | Journal port and NDJSON encoding | Shared event codec |
| `serde_json` | Read and write fleet marker JSON | Shared event JSON dependency |
| `vis-testkit` | Contract checks | None in release |
