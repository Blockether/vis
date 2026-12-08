# xtask dependencies

| Dependency | Use | Size cost |
| --- | --- | --- |
| `proc-macro2` | Line numbers of parsed code (`span-locations`) for `complexity` | Build tool only |
| `serde_json` | Read the schemas | Build tool only |
| `vis-core` | Read the implemented routes and encode gzip | Build tool only |
| `vis-contract` | Read the route table | Build tool only |
| `vis-codec` | Write the strong OpenAPI ETag | Build tool only |
| `zstd` | Compress the native OpenAPI asset during generation | Build tool only |
| `pulldown-cmark` | Parse manual Markdown with defaults off | Build tool only; already in the lock |
| `syn` | Parse branches and test items for `complexity` | Build tool only |
| `libc` (Unix only) | Open a pty for terminal client timing in `bench` | Build tool only, already in the lock |
