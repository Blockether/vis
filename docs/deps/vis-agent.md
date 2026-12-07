# vis-agent dependencies

| Dependency | Use | WASM | Size cost |
| --- | --- | --- | --- |
| `vis-gateway` | Run the engine in the same binary | Native only | The engine; the installer adds about 300 KB |
| `vis-jail-native` | The AppArmor profile text and the user namespace test of the Linux jail | Native only | Shared with `vis-gateway` |
| `vis-providers`, `vis-providers-native` | Send HTTPS requests to GitHub with the trust store and proxy of the gateway | Native only | Shared with `vis-gateway` |
| `miniz_oxide` | Inflate the gzip and ZIP release archives | Native only | Already in the dependency graph |
| `ring` | SHA-256 of downloads, random names of staging folders | Native only | Shared with `rustls` |
| `serde_json` | Read `manifest.json` and `install.json`, and the GitHub release list | Native only | Shared |
| `tokio` | Current-thread runtime for the HTTP client | Native only | Shared; features `rt` and `time` only |
| `libc` | Unix only: open-file limit, process check, `exec` of the selected engine | Native only | Shared |
| `windows-sys` | Windows only: console Ctrl-C handler, user `Path` in the registry, process check | Native only | Shared; binding crate only |
