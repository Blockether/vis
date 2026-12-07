# vis-core dependencies

| Dependency | Use | WASM | Size cost |
| --- | --- | --- | --- |
| `vis-contract` | Route and request metadata | Yes | Route table and matcher |
| `serde` | Write typed store records as JSON | Yes | Derive code for typed records |
| `serde_json` | Construct and inspect JSON values | Yes | Shared with `vis-codec` |
| `vis-codec` | Gateway wire JSON, identity, and SSE | Yes | JSON writer, SHA-256, and SSE framing |
| `miniz_oxide` | Bound gzip inflate and compress eligible answers | Yes | DEFLATE, with allocation only |
| `futures-core` | Poll local response streams without an executor dependency | Yes | Trait only |
| `jiff` | Named time zones and daylight saving time of automation cron triggers, with the IANA time zone rules | Yes; wasm and Windows get the bundled tz database | Native Unix reads `/usr/share/zoneinfo`; elsewhere the bundled database is linked |
| `jsonschema` | Validate route answers against the contract | Tests only | No release cost |
| `vis-events` | Replay state and session/fleet stream | Yes | Used only by the event route and producers |
| `vis-testkit` | Check event, provider and inference replies against the contract | Tests only | No release cost |

The View matcher uses an 8,147-byte compressed rule projection. `xtask gen`
updates it from `contract/schema/view.json`. It does not embed the full schema
or use a second JSON Schema library.

`vis-config` supplies file tiers and typed settings through the configuration port. See [vis-config](vis-config.md) for size and WASM.
