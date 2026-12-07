# vis-testkit dependencies

This crate is for tests only. Do not link it into the gateway.

| Name | Reason | Size cost |
| --- | --- | --- |
| `jsonschema` | Validates Draft 2020-12 and resolves references. Default features are off. The resolver only loads the pinned contract. Arbitrary precision keeps `i64` endpoints and larger integers exact. | No gateway binary cost. |
| `serde_json` | Loads and compares contract and fixture values. | No gateway binary cost. |
