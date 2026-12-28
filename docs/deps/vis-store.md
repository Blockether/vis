# vis-store dependencies

| Dependency | Use | Size cost |
| --- | --- | --- |
| `serde` | Typed store rows | Shared with other crates |
| `serde_json` | JSON row fields | Shared with other crates |
| `vis-codec` | Stored values, aggregate keys and the JSON projection | Shared with the gateway |
| `vis-contract` | Records that the port shares with the core: projects, sessions, Activity, Council, automations | Shared with the gateway |
