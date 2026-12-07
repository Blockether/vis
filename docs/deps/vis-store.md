# vis-store dependencies

| Dependency | Use | Size cost |
| --- | --- | --- |
| `serde` | Serialize and read the row types | Shared with other crates |
| `serde_json` | JSON fields of the row types | Shared with other crates |
| `vis-codec` | Stored values, aggregate keys and the JSON projection | Shared with the gateway |
