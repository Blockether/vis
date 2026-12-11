# vis-secrets-masking dependencies

None. The scanner is hand-written byte code, so the release binary stays under 1 MB.

| dev-dependency | why | size cost |
|---|---|---|
| serde_json | Reads the marker cases in `contract/fixtures/secrets.json` in tests. | None in the binary; already in the workspace. |
