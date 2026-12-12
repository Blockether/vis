# vis-core dependencies

| Dependency | Use | Size cost |
| --- | --- | --- |
| `vis-contract` | Route and request metadata | Route table and matcher |
| `serde` | Write typed store records as JSON | Derive code for typed records |
| `serde_json` | Construct and inspect JSON values | Shared with `vis-codec` |
| `vis-codec` | Gateway wire JSON, identity, and SSE | JSON writer, SHA-256, and SSE framing |
| `miniz_oxide` | Bound gzip inflate and compress eligible answers | DEFLATE, with allocation only |
| `futures-core` | Poll local response streams | Trait only |
| `jsonschema` | Validate route answers against the contract | No release cost |
| `jiff` | Time zones for cron automation | Native Unix reads `/usr/share/zoneinfo`; Windows links the bundled database |
| `vis-expr` | Compile view expressions once at open and patch | About 650 lines, `serde_json` only |
| `vis-events` | Replay state and session/fleet stream | Used only by the event route and producers |
| `regex-automata` | Refuse a bad regex of transcript find with 400 before the store reads | Already linked through `vis-tools` and `vis-schema`; no new crate |
| `vis-testkit` | Check event, provider and inference replies against the contract | No release cost |

The View matcher uses 8,147 bytes of compressed rules from `contract/schema/view.json` (`xtask gen`). It needs only that projection and the existing validator.

[File tiers and typed settings for the configuration port](vis-config.md).
