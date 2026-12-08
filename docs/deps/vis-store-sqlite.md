# Store dependencies

| Dependency | Use | Size cost |
| --- | --- | --- |
| `rusqlite` 0.41 | SQLite 3.54.1 API (fixes RUSTSEC-2026-0459), FTS5 and `vis_text`. `fallible_uint` keeps `usize` parameters | Bundled SQLite with FTS5. +50,144 `vis-micro` bytes over 0.32 on macOS arm64 |
| `serde` | Typed store records | Shared with other crates; measure after host integration |
| `serde_json` | JSON columns and VISJ1 documents | Shared with other crates; measure after host integration |
| `vis-codec` | Shared VISJ1, attachment and compressed schema codec | Shared with the gateway |
| `vis-store` | Storage port and row types | No external dependency |
| `sha2` | Trace and request-root digests | SHA-256 code; measure after host integration |
| `base64` | Padded attachment payloads | Small Rust codec; measure after host integration |

All native targets bundle SQLite. `.cargo/config.toml` removes FTS3, R-Tree, DBSTAT, SOUNDEX and unused interfaces. It keeps FTS5, JSON, WAL, triggers and `vis_text`.
