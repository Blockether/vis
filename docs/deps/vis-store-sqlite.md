# Store dependencies

| Dependency | Use | Size cost |
| --- | --- | --- |
| `rusqlite` 0.41 | SQLite API, bundled FTS5, and `vis_text`. Bundles SQLite 3.54.1 (RUSTSEC-2026-0459 is fixed). `fallible_uint` keeps `usize` parameters | Bundles SQLite with FTS5; see [Size](../SIZE.md) for native attribution. The move from 0.32 added 50,144 bytes to `vis-micro` (macOS arm64) |
| `serde` | Typed store records | Shared with other crates; measure after host integration |
| `serde_json` | JSON columns and VISJ1 documents | Shared with other crates; measure after host integration |
| `vis-codec` | Shared VISJ1, attachment and compressed schema codec | Shared with the gateway |
| `vis-store` | The storage port that this crate implements, and its row types | No external dependency |
| `sha2` | Trace and request-root digests | SHA-256 code; measure after host integration |
| `base64` | Encode and decode padded attachment payloads; use a tested codec instead of writing one | Small Rust codec; measure after host integration |

The build keeps the bundled engine on each native target. `.cargo/config.toml`
removes FTS3, R-Tree, DBSTAT, SOUNDEX, and SQLite interfaces the gateway does
not use. FTS5 search, JSON, WAL, triggers, and `vis_text` remain available.
