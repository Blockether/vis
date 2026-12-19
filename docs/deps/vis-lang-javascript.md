# vis-lang-javascript dependencies

| Dependency | Why | Size cost |
|---|---|---|
| roxmltree | Read the JUnit XML that bun test and node:test write | New; small, pulls only memchr, already in the workspace |
| serde_json | Tool arguments, results and the declaration | Already in the gateway |
| tokio | Timeouts and REPL state across calls | Already in the gateway |
| vis-extension | Call context, jailed shells and the worker loop | Already in the gateway |
| vis-lang | Shared result shapes, project lookup and toolchain runs | Already in the gateway |
