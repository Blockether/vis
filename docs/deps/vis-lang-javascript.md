# vis-lang-javascript dependencies

| Dependency | Why | Size cost |
|---|---|---|
| serde | The typed Oxlint report | Already in the gateway |
| serde_json | Tool arguments, results and the declaration | Already in the gateway |
| tokio | Timeouts and REPL state across calls | Already in the gateway |
| vis-extension | Call context, jailed shells and the worker loop | Already in the gateway |
| vis-lang | Shared result shapes, project lookup and toolchain runs | Already in the gateway |
| miniz_oxide | Compress worker files during the build | Build only. The gateway already links the decoder. |
