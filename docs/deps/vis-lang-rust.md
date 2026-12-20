# vis-lang-rust dependencies

| Dependency | Why | Size cost |
|---|---|---|
| vis-extension | Worker protocol and tool declarations | Already in the workspace |
| vis-lang | Language results, diagnostics and runs | Already in the workspace |
| serde | Typed payloads | Already in the workspace |
| serde_json | JSON requests and results | Already in the workspace |
| tokio | Worker tasks and deadlines | Already in the workspace |
| anyhow | Compiler errors | Already in the workspace |
| getrandom | Private driver identifiers | Already in the workspace |
| schemars | Tool schemas | Already in the workspace |
| toml | Cargo manifests | Already in the workspace |
| evcxr | Persistent Rust evaluation | Large, links rust-analyzer and its type checker |
| ra-ap-rustc_lexer | Rust syntax tokens | Also used by rust-analyzer |
