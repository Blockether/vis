# xtask dependencies

| Dependency | Use | Size cost |
| --- | --- | --- |
| `proc-macro2` | Line numbers of parsed code (`span-locations`) for `complexity` | Build tool only |
| `serde_json` | Read the schemas | Build tool only |
| `vis-core` | Read the implemented routes and encode gzip | Build tool only |
| `vis-contract` | Read the route table | Build tool only |
| `vis-codec` | Write the strong OpenAPI ETag | Build tool only |
| `zstd` | Compress the native OpenAPI asset during generation | Build tool only; no release dependency |
| `pulldown-cmark` | Parse the manual Markdown; no default features | Build tool only; already in the lock |
| `syn` | Parse the code for `complexity`: branches and test items | Build tool only |
| `libc` (Unix only) | Open a pseudo-terminal for the terminal client timing of `bench` | No | Build tool only; already in the lock |
