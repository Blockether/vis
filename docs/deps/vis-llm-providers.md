# vis-llm-providers dependencies

| Name | Reason | Size cost |
| --- | --- | --- |
| serde | Ordered transcripts and results | Build-only derives. Links DTO code on use |
| serde_json | Parse provider events and build request bodies. | Shared workspace codec, unmeasured alone |
| base64 | Encode PKCE octets and decode the Codex account claim. | Shared workspace crate, auth cost unmeasured |
| sha2 | Make the S256 challenge and the stable Copilot account key. | Shared workspace crate, auth cost unmeasured |
| vis-codec | Expand the pinned models.dev subset on first lookup. | Shared gateway Zstandard decoder |
| vis-testkit | Validate fleet and quota test outputs against the shared schemas. | No cost in the release build. |
