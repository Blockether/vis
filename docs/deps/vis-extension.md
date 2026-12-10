# vis-extension dependencies

| Dependency | Why | Size cost |
|---|---|---|
| serde | Typed arguments, service payloads and reply decoding | Required for typed JSON |
| serde_json | Control frames and opaque JSON values | Required for the pipe runtime |
| tokio | Current-thread execution, pipe I/O and channels | No network or multithread runtime in a worker-only build |
| schemars | Generate JSON Schema for manifests | Optional; not linked when manifest generation is off |
| vis-extension-macros | Derive declarations and register handlers | Optional; compile time only |
