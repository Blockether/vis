# Architecture

This file owns the decisions that every change must follow. It says how the gateway is put together.

## One core, three hosts

```mermaid
flowchart LR
  subgraph pure [wasm-safe crates]
    contract[vis-contract] --> core[vis-core]
    codec[vis-codec] --> core
    providers[vis-providers] --> core
  end
  core --> gw[vis-gateway: vis-micro, vis]
  core --> wasm[vis-wasm: web vis-micro, vis]
  store[vis-store-sqlite] --> gw
  guest[vis-guest-native] --> gw
  native_inference[vis-inference-native] -. feature full .-> gw
```

- `vis-contract`: route table, wire types, bounds, error codes. Generated parts come from `contract/` through `xtask`.
- `vis-codec`: JSON wire rules, canonical and ordered JSON, ETag hashes, VISJ1 frames, SSE framing. Pure.
- `vis-core`: all gateway behavior. Request in, response or event stream out. No I/O of its own.
- `vis-providers`: model wire styles, OAuth flows, router, error classes. Talks through the `Http` port only.
- `vis-store-sqlite`: the `Store` port on SQLite. Native only.
- `vis-guest-native`: installed runtime descriptors and the `vis-runtime/1` worker protocol. Native only.
- `vis-inference-native` and `vis-inference-ffi`: native speech and decision engines, only in native `vis`.
- `vis-gateway`: the native host: sockets, timers, files, CLI. Builds `vis-micro` and, with `full`, `vis`.
- `vis-wasm`: the browser host: a Service Worker gives `/v1/*` fetches to the core; `fetch` is the `Http` port.

## The core is single-threaded

Core code is `async`, runs on one thread and is not `Send`. State is `Rc<RefCell<..>>`, never `Arc<Mutex<..>>`.

- Native: one tokio `current_thread` runtime with a `LocalSet` runs the core. Work that blocks (SQLite, FFI
  calls into a guest, zstd of large blobs, file trees) runs on host threads; the port returns a future.
- Browser: the same futures run on the JavaScript event loop.
- A `RefCell` borrow never lives across an `.await`. Clippy `await_holding_refcell_ref` is denied.
- A wasm-safe crate says so in its manifest: `[package.metadata.vis] wasm = true`; `bin/check` then builds it for wasm.
- Core crates do not use `tokio`, `std::fs`, `std::net`, `std::process`, `std::thread`, `std::time::Instant`,
  `std::time::SystemTime` or `std::env`. `bin/check` builds them for `wasm32-unknown-unknown`.

Why: the same code runs in both hosts with no `Send` bounds, no locks and no second implementation, and a
gateway is I/O-bound.

## Ports

A port is a trait in `vis-core::ports` that a host implements. Ports return facts; the core decides.

| Port | Gives | Native | Browser |
| --- | --- | --- | --- |
| `Clock` | wall time in ms, monotonic ms, sleep | tokio time | `performance.now`, `setTimeout` |
| `Random` | random bytes, UUIDs | `getrandom` | `crypto.getRandomValues` |
| `Spawner` | run a local future in the background | `spawn_local` | `spawn_local` |
| `Store` | sessions, turns, events, settings, blobs | SQLite on a thread | SQLite wasm on OPFS (later) |
| `Http` | outbound request with a streamed body | hyper + rustls | `fetch` |
| `Guest` | run a block, guest RPC, checkpoints | worker processes | Pyodide worker (later) |
| `Files`, `Processes` | workspace files, shell Tasks | std + jail | absent: features report unavailable |
| `Secrets` | tokens, keychain | files, OS keychain | browser storage |
| `Inference` | speech and decision engine operations | `vis-inference-native` or absent | absent in micro; lazy Worker in full |

- A port that a host does not have is `None` in `Ports`; the route then gives the contract's unavailable answer.
- Port methods take and return plain data from `vis-contract`. No host type crosses a port.
- Use `async fn` in traits where the port is generic; use `LocalBoxFuture` where the core stores `Rc<dyn Port>`.
- Tests use the fake ports of `vis-core::testing`: a manual clock, counted ids, a memory store, a scripted
  provider and a scripted guest. A behavior test never sleeps and never opens a socket.

## Inference on native and web

Both editions use the same gateway core and HTTP handlers. Inference is
absent in micro. Full may load engines on demand. A full host must not
advertise an engine before its required assets and backend can run. A
missing backend and an installed backend with missing model files are
different states in the contract.

The shared layer owns route admission, capability answers, PCM framing,
control parsing, one-use ticket admission and the public state at open and
close.
`vis-inference-catalog` owns the pinned model data and digest rules.
`vis-inference-laya` prepares model inputs and reads the graph outputs with
the same tokenizer and answer rules. Micro does not link either crate. The host gives the ticket admission layer an
expiry check and a keyed tag verifier. The rest of the media state machine
still runs in the native host.
Use `vis-core::ports::Inference` as the engine boundary; it already carries
batch speech, streaming engine updates and decisions. The existing
`VoiceMedia` trait serves the live session transport, not a second model
engine. The model session (ORT or Sherpa), audio device or browser audio
node, fetching bytes, and access to files or OPFS belong to the host.

In the browser, a dedicated Worker owns model execution and model bytes.
The Service Worker owns authenticated API requests and the same route
logic as native. A page owns microphone permission and audio playback.
A Service Worker cannot accept a WebSocket upgrade or return an HTTP 101
from Fetch. An in-page media client can use a `MessagePort` with the same
one-use ticket admission. A WebSocket client needs a socket
relay that checks the lease and preserves the media frames and stop reply.
The full browser build transfers a `MessagePort` during authenticated
startup for batch speech and local decisions. Live media and the socket relay are not
implemented. The micro boot does not include inference code or weights.
The full boot includes a loader and catalog but does not fetch the model
Worker, engine or weights. See [inference.md](inference.md) for staging and
qualification.

## Requests, responses and streams

- `Gateway::handle(Request) -> Response`. `Request` has method, path, query, lower-case headers, body bytes and
  the peer facts that the host found (loopback, jailed). `Response` has status, headers and a `Body`.
- `Body` is `Empty`, `Bytes`, or `Stream` (a local stream of byte chunks: SSE, NDJSON, binary ranges).
- The core owns the middleware order: CORS, request coding, protocol gate, auth, lease touch, readiness,
  router. The host owns only bytes.
- A handler is `async fn(&Gateway, &Request, Params) -> Result<Response, ApiError>`. `ApiError` renders the
  contract error envelope. Handlers live in `vis-core/src/routes/<section>.rs`, one file for each contract section.
- JSON out goes through `vis-codec::wire`. A handler never formats JSON by hand.

## State

- `Gateway` owns the in-memory state: leases, sessions cache, turn
  claims, queues, replay rings, subscribers. Each sub-state is a struct with its own module and its own tests.
- State changes are reducer-style where the behavior is a state machine (turn, queue, goal, Task, lease):
  `fn step(state, input) -> (state, effects)`. The async shell runs the effects through ports. This keeps the
  orders testable without I/O.

## Behavior proof

1. Schema: each JSON answer in a route test is checked against its `response_schema` in `contract/schema`.
2. Fixtures: `contract/fixtures/*.json` drive the shared contract cases.
3. Golden: `tests/golden/` holds recorded golden exchanges (redacted, IDs and times normalized); the same
   requests run against the gateway and the answers are compared.
4. Clients: the TUI, SDK test suite and Companion run against the gateway in a disposable home.

The generated `docs/COMPAT.md` lists registered handlers. A route is complete
only after the schema check and, where a recording exists, golden replay pass.

## Dependencies

Small and wasm-clean first. Every dependency has a row in `docs/deps/<crate>.md` (one file for each crate, so
changes do not collide): name, reason, wasm state, size cost. Allowed base set:
`serde`, `serde_json` (pure); `tokio` (rt, net, time, process, io-util, sync, macros off), `hyper` (http1),
`rustls` with `ring`, `rusqlite` (bundled), `zstd` in native hosts only. Ask the lead before another one.

## Build

- Cargo only, at most 2 jobs. `bin/check` is the final word and the only source of release and wasm
  artifacts.

## Route registration

Put each HTTP area in `crates/core/vis-core/src/routes/<area>.rs`. Its `ROUTES` table
uses the contract method and path template as the key. Add the module and its
table to `routes/mod.rs` once. To add an operation to an existing area, change
only that area's table. Match paths, check admission and run middleware in
`Gateway`, not in a route handler.

A handler uses `Gateway::services()` for local async storage, routing, events
and guest hooks. The native store has one owner thread and a bounded request
channel. Store records do not contain SQL types. The browser host can use the
same port without threads.
