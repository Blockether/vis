# Architecture

The gateway runs a single-threaded core through host ports.

## Gateway crates

```mermaid
flowchart LR
  subgraph pure [pure crates]
    contract[vis-contract] --> core[vis-core]
    codec[vis-codec] --> core
    providers[vis-providers] --> core
  end
  core --> gw[vis-gateway: vis]
  port[vis-store] --> gw
  sqlite[vis-store-sqlite] --> port
  guest[vis-guest] --> gw
  native_inference[vis-inference] --> gw
```

| Crate | Owns |
| --- | --- |
| `vis-contract` | Routes, wire types, bounds, errors. `xtask` generates from `contract/`. |
| `vis-codec` | Pure JSON wire rules, canonical and ordered JSON, ETags, Zstandard and SSE frames. |
| `vis-core` | Gateway behavior from request to response or event stream. |
| `vis-providers` | Model wire styles, OAuth, routing and error classes through `Http`. |
| `vis-store`, `vis-store-sqlite` | The sole durable state port, `Store`, and its native SQLite backend. |
| `vis-guest` | Runtime frames. With `native`: installed descriptors, session peers and extension workers. |
| `vis-inference`, `vis-inference-ffi` | Local speech and decisions in `vis`. |
| `vis-gateway` | Native sockets, timers, files and CLI. Builds `vis`. |

## Compiled extensions

The gateway binds compiled extensions to every session runtime through `BindTools`. A session runtime does not need the extension role. An installed or loose extension with the same name takes precedence over the whole built-in extension.

The built-in Spel binds `spel.help`, `spel.spec` and `spel.installed`. Help and spec describe the full Spel API; browser actions still require the separate Spel extension. `spel.installed` reads `~/.vis/spel/sessions.sqlite3` without running the binary. Its `browsers` flag records the install setting, not the current contents of the browser cache.

## The core is single-threaded

`async` core code is `!Send`. Keep state in `Rc<RefCell<..>>` and keep `Arc<Mutex<..>>` out of the core. A Tokio `current_thread` runtime with a `LocalSet` runs it. Host threads handle blocking SQLite, guest FFI, large zstd blobs and file trees. Ports return futures.

Release `RefCell` borrows before `.await`. Clippy denies `await_holding_refcell_ref`. Core crates avoid `tokio`, `std::fs`, `std::net`, `std::process`, `std::thread`, `std::time::Instant`, `std::time::SystemTime` and `std::env`.

## Ports

Hosts implement traits from `vis-core::ports`. The core makes decisions from their results.

| Port | Gives | Native |
| --- | --- | --- |
| `Clock` | wall time in ms, monotonic ms, sleep | tokio time |
| `Random` | random bytes, UUIDs | `getrandom` |
| `Spawner` | run a local future in the background | `spawn_local` |
| `Store` | sessions, turns, events, settings, blobs | SQLite on a thread |
| `Http` | outbound request with a streamed body | hyper + rustls |
| `Guest` | run a block, guest RPC, checkpoints | worker processes |
| `Files`, `Processes` | session files, shell Tasks | std + jail |
| `Secrets` | tokens, keychain | files, OS keychain |
| `Inference` | speech and decision engine operations | `vis-inference` or absent |

- A missing port is `None` in `Ports` and gets the contract's unavailable reply.
- Pass plain `vis-contract` data. Use `async fn` for generic ports and `LocalBoxFuture` for `Rc<dyn Port>`.
- Behavior tests use `vis-core::testing` for a manual clock, counted IDs, memory store and scripted provider and guest. Keep them free of sleeps and sockets.

## Inference

Vis loads engines on demand and advertises them once the assets and backend can run. The contract distinguishes backend absence from missing model files.

| Layer | Owns |
| --- | --- |
| Shared | Route and ticket admission, capabilities, PCM framing, controls and public open and close state. |
| `vis-inference` | Pinned model data and digests (`catalog`), graph input and output and shared tokenizer and answer rules (`laya`). |
| Host | Expiry and keyed tag checks, media state, ORT or Sherpa sessions, audio devices, downloads and files. |

`vis-core::ports::Inference` handles batch speech, streaming engine updates and decisions. `VoiceMedia` carries live sessions. [Inference setup](inference.md)

## Requests, responses and streams

- `Gateway::handle(Request) -> Response` takes method, path, query, lowercase headers, body bytes and peer facts (loopback, jailed). It returns status, headers and `Body` (`Empty`, `Bytes` or local `Stream` for SSE, NDJSON or binary ranges).
- The host passes bytes. Core order is CORS, request coding, protocol gate, auth, lease touch, readiness, router.
- Handlers are `async fn(&Gateway, &Request, Params) -> Result<Response, ApiError>`. `ApiError` writes the contract envelope. Use `vis-codec::wire` for JSON.

## State

`Gateway` owns in-memory leases, session cache, turn claims, queues, replay rings and subscribers. Give each its own struct, module and tests. Turn, queue, goal, Task and lease use `fn step(state, input) -> (state, effects)`. The async shell runs effects through ports.

## Behavior proof

Check every JSON route test against its `response_schema` in `contract/schema` before calling the route complete. Run shared cases from `contract/fixtures/*.json` and exercise the TUI, SDK suite and Companion against a disposable gateway.

## Dependencies

Record name, reason and size cost in `docs/deps/<crate>.md`. Ask the lead before adding anything beyond `serde`, `serde_json` (pure), `tokio` (rt, net, time, process, io-util, sync, macros off), `hyper` (http1), `rustls` with `ring` and bundled `rusqlite`.

## Build

Use Cargo with at most two jobs. `bin/check` gates releases and is the only source of release artifacts.

## Route registration

Give each contract area a module in `crates/core/vis-core/src/routes/<area>.rs`. Register its `ROUTES` in `routes/mod.rs` once. Key entries by contract method and path template. Change only the area's table when adding an operation.

`Gateway` handles path matching, admission and middleware. Handlers use `Gateway::services()` for local async storage, routing, events and guest hooks. Native storage uses one owner thread and a bounded channel. Keep SQL types out of store records.
