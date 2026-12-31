# vis-lang dependencies

| Dependency | Why | Size cost |
|---|---|---|
| serde | Result shapes and tool arguments | Already in every worker |
| serde_json | JSON results | Already in every worker |
| vis-extension | Call context, jailed shells and the worker scratch | Already in every worker |
| schemars | JSON Schema of result and argument types | Optional; only with the `manifest` feature |
| `vis-contract` | Share grouped findings | Already linked through vis-extension |
| roxmltree | Parse JUnit for pytest, Node and Bun | Optional. Replaces two XML parsers with one. |
| miniz_oxide | Inflate embedded language sources | Optional. Already linked in the gateway. |
| tokio | One waiter for the lock of an install | Already in every worker |
| ignore | Leave out what Git ignores when a tool lists its files | Already in the gateway through `fff-search` |
