# vis-guest dependencies

| Name | Reason | Wasm state | Size cost |
| --- | --- | --- | --- |
| serde | Encode and decode typed guest frames. | Supported. | Derive macros are build-only. Shared at runtime. |
| serde_json | Encode and decode JSON Lines and the JSON text inside Python replies. | Supported. | Shared JSON code; no native library. |
| vis-testkit (test only) | Check runtime descriptors and frames against the contract. | Host tests only. | None in releases. |
