# vis-events-native dependencies

| Dependency | Use | Wasm | Size cost |
|---|---|---|---|
| `rustix` | POSIX record lock on the journal lock files | Native only, fs API only | One lock call in the native link; exact size not measured |
| `tokio` | Journal queue, receipts and blocking file work | Native only | Same runtime as the gateway |
| `vis-events` | Journal port and NDJSON encoding | Yes | Shared event codec |
| `serde_json` | Read and write fleet marker JSON | Yes | Shared event JSON dependency |
| `vis-testkit` | Contract checks | Tests only | None in release |
