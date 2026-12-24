# Architecture

The gateway runs its core in Tokio tasks, through host ports.

## Gateway crates

```mermaid
flowchart LR
  subgraph pure [pure crates]
    contract[vis-contract] --> core[vis-gateway-core]
    codec[vis-codec] --> core
    providers[vis-llm-providers] --> guard[vis-injection-guard]
    core --> guard
    guard --> engine[vis-engine]
    engine --> llm[vis-llm]
  end
  core --> gw[vis-gateway-server: vis]
  llm --> gw
  port[vis-store] --> gw
  sqlite[vis-store-sqlite] --> port
  guest[vis-guest] --> gw
  native_inference[vis-inference] --> gw
```

| Crate | Owns |
| --- | --- |
| `vis-contract` | Routes, wire types, bounds, errors. `vis-gen` generates from `contract/`. |
| `vis-codec` | Pure JSON wire rules, canonical and ordered JSON, ETags, Zstandard and SSE frames. |
| `vis-gateway-core` | Gateway behavior from request to response or event stream. |
| `vis-engine` | Turn state and request preparation. It masks through the host before inspection and drops stale cache data after edits. |
| `vis-injection-guard` | Inspect tool results before encoding. The native host supplies rules and optional classifier scoring. |
| `vis-llm` | Drive provider calls, retries, timeouts and streaming. |
| `vis-llm-providers` | Model wire styles, OAuth, routing and error classes through `Http`. |
| `vis-store`, `vis-store-sqlite` | The sole durable state port, `Store`, and its native SQLite backend. |
| `vis-guest` | Runtime frames. With `native`: installed descriptors, session peers and extension workers. |
| `vis-inference`, `vis-inference-c` | Local speech and decisions in `vis`. |
| `vis-gateway-server` | Native sockets, timers, files and CLI. Builds `vis`. |

## Shared state

The gateway has one multi-thread Tokio runtime with a worker thread per processor. Each connection, turn and background job is a task. Any free thread continues it, so many sessions run at the same time.

- Two tasks can run at the same moment. A spawned task can start before the next line of the code that spawned it.
- Do not block a worker thread for more than about 10 ms. Host threads handle blocking SQLite, guest FFI, large zstd blobs and file trees. Use `spawn_blocking` for the rest.
- Ports return a `vis_codec::future::BoxFuture`, which is `Send`.
- Start a task that nobody waits for with `server::spawn` or the `Spawner` port. Shutdown stops these tasks.
- The log says when no worker thread was free for a long time.

Ports are `Send + Sync`, owners are `Arc`, flags and counters are atomics, and all other shared values are in `vis_codec::lock::Lock`.

- Keep a lock short. Copy a value out, then call other code.
- Drop the guard before `.await`. Clippy denies `await_holding_invalid_type`.
- Never take a lock that the thread already holds. A debug build panics with the line of the first holder.
- Take two locks only in one order:
  - the session slots of `NativeTurns`, then the locks of `NativeEvents`
  - `Hub.state`, then the queue of a connection
  - `Scopes` of the extensions: `running`, `rows`, `held`
  - `Scopes` of the providers: `table`, `absent`
  - `ModelDriver`: `rows`, `config`, `live`
  - views: `entries` or `watches`, then the `record` of a view, then its `deltas` or its feed
  - `VcWatch`: `roots`, the snapshot of a root, `Hub.state`
  - provider routes: `catalog_at` or `usage`, then the locks of `ModelDriver`
- Values that change together share one lock. Check a state and change it under the same guard: `Runs` holds the turns of the host and its drain state.
- A change with an event holds the session lock of `NativeEvents` for both.
- A reader that loads a session keeps its `LoadedSession` until the subscription exists.
- To wait for a change, first register the waker or read the serial, then check the state. Else a change between the two wakes nobody.
- Keep a thread local only for a value that belongs to one thread. Say why in a comment.

Core crates avoid `tokio`, `std::fs`, `std::net`, `std::process`, `std::thread`, `std::time::Instant`, `std::time::SystemTime` and `std::env`.

## Ports

Hosts implement traits from `vis-gateway-core::ports`. The core makes decisions from their results.

| Port | Gives | Native |
| --- | --- | --- |
| `Clock` | wall time in ms, monotonic ms, sleep | tokio time |
| `Random` | random bytes, UUIDs | `getrandom` |
| `Spawner` | run a future in the background | `server::spawn` |
| `Store` | sessions, turns, events, settings, blobs | SQLite on a thread |
| `Http` | outbound request with a streamed body | hyper + rustls |
| `Guest` | run a block, guest RPC, checkpoints | worker processes |
| `Files`, `Processes` | session files, shell Tasks | std + jail |
| `Secrets` | tokens, keychain | files, OS keychain |
| `Inference` | speech and decision engine operations | `vis-inference` or absent |

- A missing port is `None` in `Ports` and gets the contract's unavailable reply.
- Pass plain `vis-contract` data. Use `async fn` for generic ports and `BoxFuture` for `Arc<dyn Port>`.
- Behavior tests use `vis-gateway-core::testing` for a manual clock, counted IDs, memory store and scripted provider and guest. Keep them free of sleeps and sockets.

## Inference

Vis loads engines on demand and advertises them once the assets and backend can run. The contract distinguishes backend absence from missing model files.

| Layer | Owns |
| --- | --- |
| Shared | Route and ticket admission, capabilities, PCM framing, controls and public open and close state. |
| `vis-inference` | Pinned model data and digests (`catalog`), graph input and output and shared tokenizer and answer rules (`laya`). |
| Host | Expiry and keyed tag checks, media state, ORT sessions, Vis C engine models, audio devices, downloads and files. |

`vis-gateway-core::ports::Inference` handles batch speech, streaming engine updates and decisions. `VoiceMedia` carries live sessions. [Inference setup](inference.md)

## Requests, responses and streams

- `Gateway::handle(Request) -> Response` takes method, path, query, lowercase headers, body bytes and peer facts (loopback, jailed). It returns status, headers and `Body` (`Empty`, `Bytes` or `Stream` for SSE, NDJSON or binary ranges).
- The host passes bytes. Core order is CORS, request coding, protocol gate, auth, lease touch, readiness, router.
- Handlers are `async fn(&Gateway, &Request, Params) -> Result<Response, ApiError>`. `ApiError` writes the contract envelope. Use `vis-codec::wire` for JSON.

## State

`Gateway` owns in-memory leases, session cache, turn claims, queues, replay rings and subscribers. Give each its own struct, module and tests. Turn, queue, goal, Task and lease use `fn step(state, input) -> (state, effects)`. The async shell runs effects through ports.

## Behavior proof

Check every JSON route test against its `response_schema` in `contract/schema` before calling the route complete. Run shared cases from `contract/fixtures/*.json` and exercise the SDK suite and Companion against a disposable gateway.

## Dependencies

Record name, reason and size cost in `docs/deps/<crate>.md`. Ask the lead before adding anything beyond `serde`, `serde_json` (pure), `tokio` (rt, net, time, process, io-util, sync, macros off), `hyper` (http1), `rustls` with `ring` and bundled `rusqlite`.

## Build

Use Cargo with at most two jobs. `.github/scripts/check --strict` gates releases and is the only source of release artifacts.

## Route registration

Give each contract area a module in `crates/gateway/vis-gateway-core/src/routes/<area>.rs`. Register its `ROUTES` in `routes/mod.rs` once. Key entries by contract method and path template. Change only the area's table when adding an operation.

`Gateway` handles path matching, admission and middleware. Handlers use `Gateway::services()` for local async storage, routing, events and guest hooks. Native storage uses one owner thread and a bounded channel. Keep SQL types out of store records.
