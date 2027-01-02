# Gateway crates

| Crate | Role |
| --- | --- |
| [`vis-gateway-core`](vis-gateway-core/) | Gateway routes and I/O ports |
| [`vis-gateway-server`](vis-gateway-server/) | Native gateway and executable entry points |
| [`vis-identity-client`](vis-identity-client/) | Pinned Native device pairing, login, renewal and logout. The host supplies the channel and keys. |
| [`vis-config`](vis-config/) | Configuration and settings |
| [`vis-engine`](vis-engine/) | Turn and prompt state |
| [`vis-events`](vis-events/) | Event streams and replay, in memory. |
| [`vis-injection-guard`](vis-injection-guard/) | Inspect tool results, withhold unsafe text and restrict secret access for the run |
| [`vis-llm`](vis-llm/) | Model driver and turn requests. The `native` feature adds the provider transport. |
| [`vis-transport`](vis-transport/) | Native TLS trust and client handshakes |
| [`vis-llm-providers`](vis-llm-providers/) | Provider protocols and routing |
| [`vis-inference-c`](vis-inference-c/) | C and C++ engines and safe Rust bindings |
| [`vis-inference`](vis-inference/) | Model catalog, speech and decision workers |
| [`vis-inference-ffi`](vis-inference-ffi/) | Offline transcription C API, iOS XCFramework and Android JNI |
| [`vis-mcp`](vis-mcp/) | Native MCP transport |
| [`vis-tools`](vis-tools/) | Tool and task rules, the port and the framing of extension workers. The `native` feature adds the host tools, the worker host and the jail. |
| [`vis-store`](vis-store/) | The storage port: the `Store` trait, its row types and typed errors |
| [`vis-store-sqlite`](vis-store-sqlite/) | The SQLite backend and its schema |
| [`vis-policy`](vis-policy/) | Access rules and path grants |
| [`vis-secrets-masking`](vis-secrets-masking/) | Find secrets in text and mask them before a model sees them |
| [`vis-cli`](vis-cli/) | Command-line interface |
| [`vis-agent`](vis-agent/) | The `vis-agent` command: engine, installer, update, switch and uninstall |

The gateway reaches durable state only through `vis_store::Store`. It chooses
the backend once, at start (`crates/gateway/vis-gateway-server/src/store/backend.rs`).

## Language tools

`vis-contract::language` owns the wire records. `vis-tools::language` counts line
changes, builds routing prompts and formats Activity presentations. None of
these functions starts a worker or publishes an event. Language extensions use the Rust SDK in
`crates/sdk/vis-lang`. Keep shared cases in `contract/fixtures/language-parity.json`.
The expected file holds key-sorted, compact UTF-8 JSON of the reference records.

The gateway ports below are still to be built. They take the live caller and
use the existing jail, process, and Activity services:

- `run(CommandSpec)` takes argv, cwd, stdin, env changes, write grants and a
  deadline. Resolve tools inside the jail. Keep stdout, stderr and exit status
  separate. Explicit env wins over hook env; null unsets a name.
- `repl_start(ReplKey, LaunchSpec)`, `request(handle, RequestSpec)`, `status`
  and `stop` use an owned process and a private response channel. Key by the
  project, adapter and launch settings; do not silently replace a live REPL.
  Correlate replies so a timed-out request cannot answer a later one.
- `project_root(start, markers)` and `source_files(paths, suffixes, limit)` use
  scoped reads. Return deterministic results and obey ignore rules and bounds.
- `check_changes(ParserAdapter)` calls the language's parser through the jail.
  The gateway owns edit hooks, revision checks and atomic writes. An adapter
  may offer a repair, but the gateway writes it only if the parser accepts it
  and the source still matches the checked revision.
- Activity publication owns the call phase, label and redaction. Adapters return
  presentation data only. Keep full tool records out of the preview path.
