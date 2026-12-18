# Store dependencies

| Dependency | Use | Size cost |
| --- | --- | --- |
| `rusqlite` 0.41 | SQLite 3.54.1 API (fixes RUSTSEC-2026-0459), FTS5. `fallible_uint` keeps `usize` parameters | Bundled SQLite with FTS5. +50,144 `vis-micro` bytes over 0.32 on macOS arm64 |
| `serde` | Typed store records | Shared with other crates; measure after host integration |
| `serde_json` | JSON columns | Shared with other crates; measure after host integration |
| `vis-codec` | Shared attachment, base64 and compressed schema codec | Shared with the gateway |
| `vis-crypto` | Verify delegation status and revocation proofs | Optional `authority` feature only. Adds ML-DSA and Ed25519; no default binary cost. |
| `vis-store` | Storage port and row types | No external dependency |
| `sha2` | Trace and request-root digests | SHA-256 code; measure after host integration |
| `ring` 0.17 | ChaCha20-Poly1305 seals each stored secret value and a random nonce | Already linked by the gateway for TLS; the AEAD adds about 20 KB to the binary |
| `base64` | Padded attachment payloads | Small Rust codec; measure after host integration |
| `vis-schema` | Regex find in a transcript with the JavaScript syntax VS Code uses, translated as for schema patterns | Already linked by the gateway; no new crate |
| `memchr` | Substring search in session find, with the needle prepared once | Already built for `serde_json`; no new crate |

All native targets bundle SQLite. `.cargo/config.toml` removes FTS3, R-Tree, DBSTAT, SOUNDEX and unused interfaces. It keeps FTS5, JSON, WAL and triggers.
