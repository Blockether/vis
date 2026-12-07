# vis-tools-native dependencies

| Dependency | Use | Wasm | Size cost |
|---|---|---|---|
| `serde_json` | Callback values and Activity data | No new wasm edge | Shared with the gateway |
| `vis-engine` | Turn tool and run ports | Native join only | No new third-party dependencies |
| `vis-guest` | Neutral worker port | Native join only | Shared wire types |
| `vis-guest-native` | Verified callback peer | Native only | No interpreter in the host |
| `vis-jail-native` | File checks and confined worker launch | Native only | Loads the staged jail library |
| `vis-policy` | Live file and process policy | Native join only | Shared policy |
| `vis-tools` with `native` | File, search and Task adapters | Native only | Enables `rustix` and `ignore` |
| `vis-providers` (test) | Scripted provider and canonical request | Test only | Not in the binary |
| `vis-testkit` (test) | Contract schemas and fixtures | Test only | Not in the binary |
| `vis-core` | SDK shell route port | Native adapter only | Already in the gateway |
| `base64` | SDK bytes and image encoding | Native adapter only | Already in `vis-tools` |
| `rustix` | Descriptor-relative file access | Native only | Already in native `vis-tools` |
