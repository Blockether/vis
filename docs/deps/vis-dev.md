# vis-dev dependencies

| Dependency | Use | Size cost |
| --- | --- | --- |
| `serde_json` | Read the schemas | Build tool only |
| `vis-codec` | Write the strong OpenAPI ETag | Build tool only |
| `zstd` | Compress the native OpenAPI asset during generation | Build tool only |
| `pulldown-cmark` | Parse manual Markdown with defaults off | Build tool only; already in the lock |
| `libc` (Unix only) | Open a pty for terminal client timing in `bench` | Build tool only, already in the lock |
