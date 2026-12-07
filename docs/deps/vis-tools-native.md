# vis-tools-native dependencies

| Dependency | Use | Size cost |
|---|---|---|
| `serde_json` | Callback values and Activity data | Shared with the gateway |
| `vis-engine` | Turn tool and run ports | No new third-party dependencies |
| `vis-guest` | Neutral worker port | Shared wire types |
| `vis-guest-native` | Verified callback peer | No interpreter in the host |
| `vis-jail-native` | File checks and confined worker launch | Loads the staged jail library |
| `vis-policy` | Live file and process policy | Shared policy |
| `vis-tools` with `native` | File, search and Task adapters | Enables `rustix` and `ignore` |
| `vis-providers` (test) | Scripted provider and canonical request | Not in the binary |
| `vis-testkit` (test) | Contract schemas and fixtures | Not in the binary |
| `vis-core` | SDK shell route port | Already in the gateway |
| `base64` | SDK bytes and image encoding | Already in `vis-tools` |
| `rustix` | Descriptor-relative file access | Already in native `vis-tools` |
