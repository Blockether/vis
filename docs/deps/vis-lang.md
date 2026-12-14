# vis-lang dependencies

| Dependency | Why | Size cost |
|---|---|---|
| serde | Result shapes and tool arguments | Already in every worker |
| serde_json | JSON results | Already in every worker |
| vis-extension | Call context, jailed shells and the worker scratch | Already in every worker |
| schemars | JSON Schema of result and argument types | Optional; only with the `manifest` feature |
| `vis-contract` | Share grouped findings | Already linked through vis-extension |
