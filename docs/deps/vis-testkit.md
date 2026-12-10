# vis-testkit dependencies

Use this crate only in tests.

| Name | Reason | Size cost |
| --- | --- | --- |
| `jsonschema` | Draft 2020-12 validation, defaults off. Resolves only pinned contract refs. Keeps `i64` endpoints and larger integers exact | No gateway binary cost. |
| `serde_json` | Load and compare contract and fixture values | No gateway binary cost. |
| `tempfile` (dev) | Test contract lookup from a second checkout | No gateway binary cost. |
