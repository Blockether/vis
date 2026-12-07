# vis-events dependencies

| Dependency | Use | Size cost |
|---|---|---|
| `futures-core` | The byte stream interface | Already in `vis-core` |
| `serde_json` | Wire payload values | Already in `vis-core` |
| `vis-codec` | Canonical JSON and SSE frames | Shared workspace codec |
| `vis-testkit` | Contract checks | None in release |
