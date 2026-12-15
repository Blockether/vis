# vis-relay-server dependencies

The transport of the native Companion push relay. Grants, routes and answers belong to
`vis-relay-core`; this crate serves them over HTTP/1.1 and answers the core's questions about
the request body, the rate-limit counters and the provider call.

| Dependency | Use | Size cost |
| --- | --- | --- |
| `vis-relay-core` | Hold the grants, the routes and the answers | Stateless code only: no store, no clock, no socket |
| `tokio` | Current-thread runtime, `LocalSet`, TCP listener and timers | `rt`, `net`, `time` and `macros`; no `process`, no `fs`, no thread pool |
| `hyper` | Serve HTTP/1.1 | HTTP/1.1 server only; no client and no HTTP/2 |
| `hyper-util` | Adapt a Tokio socket and timer to Hyper | Adapter only |
| `http-body-util` | Collect request frames and build reply bodies | Body helpers only |
| `bytes` | Body buffers | Shared with `hyper` |
| `reqwest` | HTTPS POST with HTTP/2 for APNs, no redirects | Brings `rustls` and its providers, the largest cost here. Shared with `vis-model` and `vis-tui-wire` |
| `serde_json` | The timeout envelope, and the core's own JSON | Shared with `vis-relay-core` |

The core is not `Send`, so a request is served on the thread that accepted it, inside a
`LocalSet`. Without one, `spawn_local` panics and nothing is served.

## Limits

The counters copy `crates/relay/vis-relay-worker/cloudflare/wrangler.jsonc`: 5 mints a minute per address, 60
push attempts a minute per address, 20 pushes a minute per device. The table holds 4096 live
counters and refuses new keys past that instead of forgetting an old one, so a flood of forged
grants cannot hand itself a fresh budget.

The body cap is 16384 bytes and `MAX_REQUEST_BYTES` may only tighten it. A request has 30
seconds in total, a provider call has 10, and a header block past 32 KiB is refused before it
is parsed.

`RELAY_ORIGIN` is required and is the only source of the `relay_url` a grant carries: `Host`,
`X-Forwarded-For` and `CF-Connecting-IP` are the caller's words and are never read. A relay
behind a proxy therefore sees one address for every caller; bind `RELAY_BIND` (default
`127.0.0.1:8787`) to a proxy only when that proxy is the caller's own.
