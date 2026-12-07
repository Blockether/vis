# vis-inference-laya dependencies

| Dependency | Use | Size cost |
| --- | --- | --- |
| `vis-core` | Use decision work and refusal types | Not a dependency of micro |
| `serde_json` | Read model config and give decision replies | Already in the full host |
| `tokenizers` with `fancy-regex` | Use the pinned tokenizer exactly | Moves the native code; no micro cost |
