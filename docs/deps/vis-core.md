# vis-core dependencies

| Dependency | Use | Size cost |
| --- | --- | --- |
| `vis-contract` | Route and request metadata | Route table and matcher |
| `serde` | Write typed store records as JSON | Derive code for typed records |
| `serde_json` | Construct and inspect JSON values | Shared with `vis-codec` |
| `vis-codec` | Gateway wire JSON, identity, and SSE | JSON writer, SHA-256, and SSE framing |
| `miniz_oxide` | Bound gzip inflate and compress eligible answers | DEFLATE, with allocation only |
| `futures-core` | Poll local response streams without an executor dependency | Trait only |
| `jsonschema` | Validate route answers against the contract | No release cost |
| `jiff` | Time zone rules for automation cron triggers | Native Unix reads `/usr/share/zoneinfo`; Windows links the bundled database |
| `vis-events` | Replay state and session/fleet stream | Used only by the event route and producers |
| `vis-testkit` | Check event, provider and inference replies against the contract | No release cost |

The View matcher uses an 8,147-byte compressed rule projection. `xtask gen`
updates it from `contract/schema/view.json`. It does not embed the full schema
or use a second JSON Schema library.

`vis-config` supplies file tiers and typed settings through the configuration port. See [vis-config](vis-config.md) for size.
