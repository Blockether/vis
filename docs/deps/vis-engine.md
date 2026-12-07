# Engine dependencies

| Dependency | Use | Wasm | Size cost |
| --- | --- | --- | --- |
| serde | Turn and transcript DTOs. | Yes | Already in gateway; adds DTO code. |
| serde_json | Contract wire values. | Yes | Already in gateway; no new library. |
| vis-codec | Prompt digests. | Yes | Uses the existing SHA-256 codec. |
| vis-config | The `titling:` block of the merged configuration for automatic titles. | Yes | Already in every host; adds no library. |
| vis-core | Common system prompt parts and their order. | Yes | Moves the existing assembly code; adds no library to the gateway. |
| vis-providers | Canonical request, stream and error data. | Yes | Already in gateway; no transport. |
| vis-testkit | Offline wire checks. | Tests only | No release cost. |
