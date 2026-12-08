# vis-gateway dependencies

| Dependency | Use | Size cost |
| --- | --- | --- |
| `vis-cli` | Parse engine commands and render pinned help | Includes CLI text and validation; no other dependencies |
| `vis-codec` | Discovery record JSON and key digest | Shared with `vis-core` |
| `vis-store` | The storage port: each store call of the gateway goes through its `Store` trait | Row types and the trait; no new external dependency |
| `vis-store-sqlite` | The SQLite backend. Only `store/backend.rs` opens it | Includes bundled SQLite |
| `vis-core` | Run the gateway logic | Route handlers and middleware |
| `vis-contract` | Check route audience and response kind for the owned pipe | Reuses the route table linked by `vis-core` |
| `vis-inference-native` | Install the local model port if its sidecars open | `full` only; 1,743,904 bytes on macOS arm64 with the media commands and all inference dependencies |
| `tokio` | Local executor, TCP, timers, stop signals, and sound previews | Uses standard-library child processes; no Tokio process feature |
| `hyper` | Serve and send HTTP/1.1 | Gateway server uses HTTP/1.1; the outbound provider client enables HTTP/2 and TLS |
| `hyper-util` | Adapt Tokio sockets for Hyper | Adapter only |
| `http-body-util` | Collect HTTP request frames | Body helpers only |
| `getrandom` | Get random bytes for credentials and leases | System random source |
| `ring` | Sign VAPID tokens, bind live voice tickets, encrypt browser push records, and sign MCP DPoP proofs and client assertions (ES256, RS256) | Already in the TLS graph; see the native Web Push row in [Size](../SIZE.md) |
| `md5` | Make the stable UUID v3 presentation IDs of the recorded exchanges; not used for authentication | Not in `vis-micro`; part of the full voice size result in [Inference](../subsystems/inference.md) |
| `vis-testkit` | Check route answers with the contract | No release cost |
| `notify` | Watch each workspace root that a client reads with `GET /v1/sessions/:sid/vc`, so the version-control cache refreshes without polling | FSEvents on macOS, inotify on Linux, ReadDirectoryChanges on Windows; no default features except `macos_fsevent`; not measured alone |
| `qrcode` | Encode the terminal QR code of the Companion pairing link, the same matrix as ZXing in the pinned gateway | No default features and no dependencies; not measured alone |
| `serde_json` | Read and write the shared discovery record without a host-specific format | Shares the core's existing JSON dependency |
| `libc` | Use POSIX record file locks, local PID checks, and interface addresses | POSIX calls only; already a Tokio dependency |
| `vis-events` | Session and fleet event hub | Shared with `vis-core` |
| `vis-events` (feature `native`) | Journal files and sequence range reservations | Includes the host file adapter and POSIX record lock |
| `vis-engine` | Run turns and maintain the session queue | Adds the turn loop to the host |
| `vis-providers` | Canonical requests and responses at the turn boundary | Shared with the turn engine; no transport |
| `vis-providers-native` | Outbound HTTP, TLS and provider credentials | See the production join measurement in [Size](../SIZE.md) |
| `vis-model` | Select a provider and run the canonical model call | Included in the production join measurement |
| `vis-mcp-native` | Read MCP over the shared HTTP port or a jailed stdio service | See the measured production binding in [Size](../SIZE.md) |
| `vis-guest` | Neutral worker messages | Included in the production join measurement |
| `vis-guest-native` | Launch installed Unix workers and verify Windows CLI packages and grants | Uses the same package parser and digest. The worker is a separate artifact. |
| `vis-tools` | Worker tool ports | Included in the production join measurement |
| `vis-tools-native` | Run tools in the session worker and the host | Included in the production join measurement |
| `vis-jail-native` | Resolve paths in settings and confine the worker | Loads the pinned jail library at runtime |
| `vis-policy` | Check project access and limit worker grants | Shares policy rules and bounds |
| `vis-jail-native` | Observe PIDs and load the pinned copy-in provider for the runtime CLI | No static jail code. The adapter loads the existing release DLL and helper. |

`vis-config` gives the native adapter its file port and typed configuration. See [vis-config](vis-config.md) for size.
