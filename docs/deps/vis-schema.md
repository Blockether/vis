# JSON Schema dependencies

| Dependency | Use | Wasm | Size cost |
|---|---|---|---|
| `serde_json` | Schema and instance values; exact number tokens and input order | Yes | Already linked with the same features. No new package. |
| `regex-automata` | Compile and match `pattern` and `patternProperties`; check the `regex` format | Yes | Already linked by native search. No new package. The code used by the validator is in the link measurement below. |

A stable stripped macOS arm64 `vis-micro` on base `3f06ac98` is 8,099,856
bytes. A temporary call site that calls both public entry points is
8,183,072 bytes, an increase of 83,216 bytes. This includes the two library
calls, the probe, the bundled meta-schema documents and the IDN table.
The link cost of each dependency was not measured separately. No production
host uses the crate in this change. See [the size ledger](../SIZE.md).
