# vis-events dependencies

| Dependency | Use | Size cost |
|---|---|---|
| `futures-core` | Byte streams | Already in `vis-gateway-core` |
| `serde` | Read the envelope of an event | Already in `vis-gateway-core` |
| `serde_json` | Wire payload values | Already in `vis-gateway-core` |
| `vis-codec` | Canonical JSON and SSE frames | Shared workspace codec |
| `vis-testkit` | Contract checks | None in release |
