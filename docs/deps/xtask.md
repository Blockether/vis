# xtask dependencies

| Dependency | Use | WASM | Size cost |
| --- | --- | --- | --- |
| `proc-macro2` | Line numbers of parsed code (`span-locations`) for `complexity` | Yes | Build tool only |
| `serde_json` | Read the schemas | Yes | Build tool only |
| `vis-core` | Read the implemented routes and encode gzip | Yes | Build tool only |
| `vis-contract` | Read the route table | Yes | Build tool only |
| `vis-codec` | Write the strong OpenAPI ETag | Yes | Build tool only |
| `zstd` | Compress the native OpenAPI asset during generation | No | Build tool only; no release dependency |
| `pulldown-cmark` | Parse the manual Markdown; no default features | Yes | Build tool only; already in the lock |
| `syn` | Parse the code for `complexity`: branches and test items | Yes | Build tool only |
