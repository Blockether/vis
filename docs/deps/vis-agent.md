# vis-agent dependencies

| Dependency | Use | Size cost |
| --- | --- | --- |
| `vis-gateway-server` | Run the engine in the same binary | Engine plus about 300 KB for the installer |
| `vis-guest` (`native`) | Runtime package manifests and platform targets | Shared with `vis-gateway-server` |
| `vis-llm-providers`, `vis-llm` (`native`) | GitHub HTTPS with the gateway trust store and proxy | Shared with `vis-gateway-server` |
| `miniz_oxide` | Inflate the gzip and ZIP release archives | Already linked |
| `crc32fast` | Check gzip and ZIP CRC-32; fast in debug builds too | About 10 KB of tables, no new dependencies |
| `ring` | Download SHA-256 and random staging names | Shared with `rustls` |
| `semver` | Compare runtime update versions | Small parser, no dependencies |
| `serde` | Decode runtime release manifests with exact keys | Already linked via the gateway |
| `url` | Parse URLs and resolve relative runtime assets and redirects | URL parser and IDNA tables |
| `serde_json` | Read `manifest.json`, `install.json` and GitHub releases | Shared |
| `tokio` | Current-thread runtime for the HTTP client | Shared, with only `rt` and `time` |
| `libc` | Unix open-file limit, process checks and engine `exec` | Shared |
| `windows-sys` | Windows console Ctrl-C, registry user `Path` and process checks | Shared bindings only |
