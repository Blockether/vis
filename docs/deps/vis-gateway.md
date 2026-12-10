# vis-gateway dependencies

| Dependency | Use | Size cost |
| --- | --- | --- |
| `vis-cli` | Parse commands and render pinned help | CLI text and validation alone |
| `vis-codec` | Discovery record JSON and key digest | Shared with `vis-core` |
| `vis-store` | Route all store calls through `Store` | Rows and trait only |
| `vis-store-sqlite` | SQLite backend, opened only by `store/backend.rs` | Includes bundled SQLite |
| `vis-core` | Run the gateway logic | Route handlers and middleware |
| `vis-contract` | Check route audience and response kind for the owned pipe | Reuses the route table linked by `vis-core` |
| `vis-inference` | Local model port when sidecars open | `full` only. 1,743,904 bytes on macOS arm64 with media commands and inference dependencies |
| `tokio` | Local executor, TCP, timers, stop signals, and sound previews | Standard-library child processes, Tokio `process` off |
| `hyper` | Serve and send HTTP/1.1 | HTTP/1.1 server. Outbound provider client adds HTTP/2 and TLS |
| `hyper-util` | Adapt Tokio sockets for Hyper | Adapter only |
| `http-body-util` | Collect HTTP request frames | Body helpers only |
| `getrandom` | Get random bytes for credentials and leases | System random source |
| `ring` | Sign VAPID, bind live voice tickets, encrypt Web Push, and sign MCP DPoP proofs and client assertions (ES256, RS256) | Shared with TLS. Web Push added 16,688 bytes per edition on macOS arm64 at `f529eb9` |
| `md5` | Stable UUID v3 voice presentation IDs, for display only | Included in [inference size](../subsystems/inference.md) |
| `vis-testkit` | Check route answers with the contract | No release cost |
| `notify` | Refresh the version-control cache by watching roots read via `GET /v1/sessions/:sid/vc`. Make the kept session prompt parts old when a skill, guidance, configuration or extension file changes | FSEvents on macOS, inotify on Linux, ReadDirectoryChanges on Windows. Defaults off except `macos_fsevent`. Unmeasured alone |
| `qrcode` | Companion pairing QR in the terminal, using the same matrix as ZXing | Defaults off, no dependencies, unmeasured alone |
| `windows-sys` | Rename a runtime package without replacing an existing package on Windows | Shared bindings only |
| `serde` | Encode and decode runtime install receipts | Already linked through serialization |
| `serde_json` | Shared cross-host discovery record | Shares the core's existing JSON dependency |
| `libc` | Use POSIX record file locks, local PID checks, and interface addresses | POSIX calls only, shared with Tokio |
| `vis-events` | Session and fleet event hub | Shared with `vis-core` |
| `vis-events` (feature `native`) | Journal files and sequence range reservations | Includes the host file adapter and POSIX record lock |
| `vis-engine` | Run turns and maintain the session queue | Adds the turn loop to the host |
| `vis-providers` | Canonical requests and responses at the turn boundary | Shared with the turn engine; no transport |
| `vis-model` (`native`) | Select a provider and run the canonical model call. Outbound HTTP, TLS and provider credentials | Included in the production build measurement below |
| `vis-mcp` | Read MCP over the shared HTTP port or a jailed stdio service | MCP and client callbacks added 66,800 Micro and 83,216 Full bytes on macOS arm64 |
| `vis-guest` (`native`) | Neutral worker messages. Launch installed Unix workers and verify Windows CLI packages and grants | Shared parser and digest. Separate worker artifact |
| `vis-tool-spel` | Bind the offline Spel catalog and read its selected installation | Embedded catalog and adapter; shares JSON and bundled SQLite; binary delta unmeasured |
| `vis-tools` (feature `native`) | Supply worker tool ports and run tools in the session worker and the host | Included in the production join measurement |
| `vis-guest` (`native`, `jail`) | Resolve paths in settings and confine the worker | Loads the pinned jail library at runtime |
| `vis-policy` | Check project access and limit worker grants | Shares policy rules and bounds |
| `vis-guest` (`native`, `jail` on Windows) | Observe PIDs and load the pinned copy-in provider for the runtime CLI | Loads the pinned DLL and helper at runtime |

The macOS arm64 production build added 2,379,264 Micro bytes and 1,615,744 Full bytes for the provider fleet, turn host and confined workers together.

[Native settings file port and typed configuration](vis-config.md).
