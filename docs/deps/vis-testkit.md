# vis-testkit dependencies

This crate is for tests only. Do not link it into the gateway.

| Name | Reason | Wasm state | Size cost |
| --- | --- | --- | --- |
| `jsonschema` | Validates Draft 2020-12 and resolves references. Default features are off. The resolver only loads the pinned contract. Arbitrary precision keeps `i64` endpoints and larger integers exact. | Host tests only | No gateway binary cost. |
| `serde_json` | Loads and compares contract and fixture values. | Pure Rust; this use is host only. | No gateway binary cost. |
