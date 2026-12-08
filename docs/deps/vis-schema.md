# JSON Schema dependencies

| Dependency | Use | Size cost |
|---|---|---|
| `serde_json` | Schema and instance values with exact numbers and input order | Already linked with the same features |
| `regex-automata` | Match `pattern` and `patternProperties` and check `regex` format | Shared with native search. Validator cost included below |

Stable stripped macOS arm64 `vis-micro` at `3f06ac98` grew from 8,099,856 to 8,183,072 bytes (+83,216) in a probe calling both public entries. This includes both calls, the bundled meta-schemas and IDN table. The probe measured both dependencies together.
