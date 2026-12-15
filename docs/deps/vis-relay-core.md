# vis-relay-core dependencies

| Crate | Why | Size cost |
| --- | --- | --- |
| `vis-contract` | Gateway and relay share routes | Static strings and method matcher |
| `serde`, `serde_json` | Grant claims, provider messages and replies | Shared with both hosts |
| `ring` | AES-GCM, SHA-256, ES256 and RS256 | Crypto code in both hosts, included in the 325 KiB Worker module |
| `base64` | PEM, grants and JWT encoding | Small codec in the same module |
