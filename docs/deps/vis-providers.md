# vis-providers dependencies

| Name | Reason | WASM state | Size cost |
| --- | --- | --- | --- |
| serde | Read and write ordered transcript and result data. | Builds for wasm32. | Derive macros are build-only; DTO code is linked when used. |
| serde_json | Parse provider events and build request bodies. | Builds for wasm32. | Already in the workspace; linked codec size is not measured. |
| base64 | Encode PKCE octets and decode the Codex account claim. | Builds for wasm32. | Already in the workspace; auth-only link cost not measured. |
| sha2 | Make the S256 challenge and the stable Copilot account key. | Builds for wasm32. | Already in the workspace; auth-only link cost not measured. |
| vis-codec | Expand the pinned models.dev subset on first lookup. | Builds for wasm32. | Reuses the gateway Zstandard decoder. See [Size](../SIZE.md) for executable sizes. |
| vis-testkit | Validate fleet and quota test outputs against the shared schemas. | Test only. | No cost in the release build. |
