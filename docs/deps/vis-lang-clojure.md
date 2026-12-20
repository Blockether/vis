# vis-lang-clojure dependencies

| Dependency | Why | Size cost |
|---|---|---|
| vis-extension | Worker protocol and tool declarations | Already in the workspace |
| vis-lang | Language results, diagnostics and runs | Already in the workspace |
| serde | Typed payloads | Already in the workspace |
| serde_json | JSON requests and results | Already in the workspace |
| tokio | Worker tasks and deadlines | Already in the workspace |
| miniz_oxide | Compress worker files during the build | Build only. The gateway already links the decoder. |
