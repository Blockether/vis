# vis-gateway dependencies

| Dependency | Use | WASM | Size cost |
| --- | --- | --- | --- |
| `jiff` | Time zone rules for automation cron triggers, given to `vis-core` as its zone rules | Native only | Native Unix reads `/usr/share/zoneinfo`; Windows links the bundled database. The browser build carries no database |
| `vis-cli` | Parse engine commands and render pinned help | Native only | Includes CLI text and validation; no other dependencies |
| `vis-codec` | Discovery record JSON and key digest | Yes | Shared with `vis-core` |
| `vis-store-sqlite` | Open the native database on the store thread | Native only | Includes bundled SQLite |
| `vis-core` | Run the gateway logic | Yes | Route handlers and middleware |
| `vis-contract` | Check route audience and response kind for the owned pipe | Yes | Reuses the route table linked by `vis-core` |
| `vis-inference-native` | Install the local model port if its sidecars open | No | `full` only; 1,743,904 bytes on macOS arm64 with the media commands and all inference dependencies |
| `tokio` | Local executor, TCP, timers, stop signals, and sound previews | Host only | Uses standard-library child processes; no Tokio process feature |
| `hyper` | Serve and send HTTP/1.1 | Host only | Gateway server uses HTTP/1.1; the outbound provider client enables HTTP/2 and TLS |
| `hyper-util` | Adapt Tokio sockets for Hyper | Host only | Adapter only |
| `http-body-util` | Collect HTTP request frames | Host only | Body helpers only |
| `getrandom` | Get random bytes for credentials and leases | Host only | System random source |
| `ring` | Sign VAPID tokens, bind live voice tickets, encrypt browser push records, and sign MCP DPoP proofs and client assertions (ES256, RS256) | Host only | Already in the TLS graph; see the native Web Push row in [Size](../SIZE.md) |
| `md5` | Make the stable UUID v3 presentation IDs of the recorded golden exchanges; not used for authentication | `vis` only | Not in `vis-micro` or Wasm; part of the full voice size result in [Inference](../subsystems/inference.md) |
| `vis-testkit` | Check route answers with the contract | Tests only | No release cost |
| `qrcode` | Encode the terminal QR code of the Companion pairing link, the same matrix as ZXing in the pinned gateway | Host only | No default features and no dependencies; not measured alone |
| `serde_json` | Read and write the shared discovery record without a host-specific format | Yes | Shares the core's existing JSON dependency |
| `libc` | Use POSIX record file locks, local PID checks, and interface addresses | Unix host only | POSIX calls only; already a Tokio dependency |
| `vis-events` | Session and fleet event hub | Yes | Shared with `vis-core` |
| `vis-events-native` | Journal files and sequence range reservations | Native only | Includes the host file adapter and POSIX record lock |
| `vis-engine` | Run turns and maintain the session queue | Yes | Adds the turn loop to the host |
| `vis-providers` | Canonical requests and responses at the turn boundary | Yes | Shared with the turn engine; no transport |
| `vis-providers-native` | Outbound HTTP, TLS and provider credentials | Native only | See the production join measurement in [Size](../SIZE.md) |
| `vis-model` | Select a provider and run the canonical model call | Native use; WASM-safe crate | Included in the production join measurement |
| `vis-mcp-native` | Read MCP over the shared HTTP port or a jailed stdio service | Host only | See the measured production binding in [Size](../SIZE.md) |
| `vis-guest` | Neutral worker messages | Native use; WASM-safe crate | Included in the production join measurement |
| `vis-guest-native` | Launch installed Unix workers and verify Windows CLI packages and grants | Native only | Uses the same package parser and digest. The worker is a separate artifact. |
| `vis-tools` | Worker tool ports | Native use | Included in the production join measurement |
| `vis-tools-native` | Run tools in the session worker and the host | Unix native only | Included in the production join measurement |
| `vis-jail-native` | Resolve paths in settings and confine the worker | Unix native only | Loads the pinned jail library at runtime |
| `vis-policy` | Check project access and limit worker grants | Unix native only | Shares policy rules and bounds |
| `vis-jail-native` | Observe PIDs and load the pinned copy-in provider for the runtime CLI | Windows only | No static jail code. The adapter loads the existing release DLL and helper. |

`vis-config` gives the native adapter its file port and typed configuration. See [vis-config](vis-config.md) for size and WASM.
