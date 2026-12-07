# vis-policy dependencies

| Name | Reason | Wasm state | Size cost |
| --- | --- | --- | --- |
| `regex-lite` | Match path and network globs. | Yes | Small engine; does not link full `regex`. |
