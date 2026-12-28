# vis-dev dependencies

| Dependency | Use | Size cost |
| --- | --- | --- |
| `serde` | Read the known parts of the schemas and the Clippy output as types | Build tool only; already in the lock |
| `serde_json` | Read the schemas | Build tool only |
| `vis-codec` | Write the strong OpenAPI ETag | Build tool only |
| `zstd` | Compress the native OpenAPI asset during generation | Build tool only |
| `pulldown-cmark` | Parse manual Markdown with defaults off | Build tool only; already in the lock |
| `libc` (Unix only) | Stop the gateway process group and read CPU times in `bench` | Build tool only, already in the lock |

No bin here may need `vis-contract`, also not through another crate: `vis-gen` writes that crate, and must run when a
contract change breaks it.
