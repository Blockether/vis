# vis-inference-laya dependencies

| Dependency | Use | Wasm | Size cost |
| --- | --- | --- | --- |
| `vis-core` | Use decision work and refusal types | Yes | Not a dependency of micro |
| `serde_json` | Read model config and give decision replies | Yes | Already in the full host |
| `tokenizers` with `fancy-regex` | Use the pinned tokenizer exactly | With `unstable_wasm` | Moves the native code; separate lazy module in full web; no micro cost |
