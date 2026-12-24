# vis-llm-providers dependencies

| Name | Reason | Size cost |
| --- | --- | --- |
| serde | Ordered transcripts and results | Build-only derives. Links DTO code on use |
| serde_json | Parse provider events and build request bodies. | Shared workspace codec, unmeasured alone |
| base64 | Encode PKCE octets and decode the Codex account claim. | Shared workspace crate, auth cost unmeasured |
| vis-contract | Limits, catalog and price types, and the tolerant readers of provider JSON | Shared contract crate. The gateway already links it |
| vis-codec | Expand the pinned models.dev subset on first lookup. SHA-256 for sign-in. | Shared gateway codec |
| vis-testkit | Validate fleet and quota test outputs against the shared schemas. | No cost in the release build. |
