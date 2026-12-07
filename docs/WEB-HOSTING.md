# Host the Vis browser gateway

## Origin and files

Serve `vis-micro` and `vis` at `/` on different HTTPS origins. Each origin
has its own HTTP router, gateway and private file store (OPFS). Use HTTP
only on loopback for tests. The Service Worker scope includes `/v1/`. Do not
forward unmatched `/v1/` requests to another gateway. Do not serve other
applications or third-party scripts on these origins.

Use the `vis-micro-web` and `vis-web` archives from `bin/release --with-web`.
For each edition, **`manifest.json.files` is the complete static asset
inventory**: each entry has the relative `file` path, the exact `bytes` count
and `sha256` of the file before HTTP content encoding. Publish the contents
of that same archive. Do not mix files from different archives. Check the
inventory after extraction. For example, from each archive root:

```sh
node --input-type=module - <<'JS'
import { createHash } from "node:crypto";
import { createReadStream, readFileSync } from "node:fs";

const manifest = JSON.parse(readFileSync("manifest.json", "utf8"));
console.log(manifest.edition);
for (const {file, bytes, sha256} of manifest.files) {
  const hash = createHash("sha256");
  let size = 0;
  for await (const chunk of createReadStream(file)) {
    size += chunk.length;
    hash.update(chunk);
  }
  if (size !== bytes || hash.digest("hex") !== sha256) {
    throw new Error(`Incorrect asset: ${file}`);
  }
  console.log(sha256, size, file);
}
JS
```

| Asset group | `vis-micro` | `vis` |
| --- | --- | --- |
| Page, configuration, Service Worker, boot and route modules (`pkg/`) | Included | Included |
| Durable storage and YAML (`pkg/`, `sqlite/`), provider and turn worker (`turns/`) | On request | On request |
| Compressed OpenAPI; manual and tokenizer when staged | On request | On request |
| Inference workers, engine assets and staged model packs (`inference/`) | No | On request |
| Approved interpreter USTAR package | Separate distribution | Separate distribution |

For a local build, use `bin/web-package` or `bin/web-package --full`.
`node web/sizes.mjs --storage --turns` reports the package groups and
compressed boot sizes. Add `--full` to measure `target/web-full`.
Do not publish fixture code or test archives. `config.js` may contain public
profile settings, but not secrets. A local change to it changes its digest.

Serve `.js` and `.mjs` as `text/javascript`, `.wasm` as `application/wasm`,
and `openapi.json.gz` as `application/gzip` without `Content-Encoding`.
Serve `index.html` as `text/html; charset=utf-8`, JSON as `application/json`,
and model packs as `application/octet-stream`. Set
`X-Content-Type-Options: nosniff`. Return 404 for files that are not present;
do not return the index page for a missing module.

Publish the assets before the new worker scripts. Serve stable page, worker,
configuration and asset-index URLs with `Cache-Control: no-cache` or
`no-store`. The page uses `updateViaCache: "none"`. Content-addressed boot,
route and model URLs can use `Cache-Control: public, max-age=31536000,
immutable`. The turn, storage and YAML Wasm paths have a `?v=<sha256>` query
and a matching integrity check. Do not strip the query from the cache key.
Keep the old boot and route pair and the old digest-keyed Wasm responses
available until old clients leave. If the origin cannot retain queries as
versions, use `no-store` and retire old clients before removing their assets.
A mismatched Wasm reply fails the integrity check; it does not start a worker
with old bytes. Clear the bad CDN entry and reconnect.

## Security headers

Use this policy as an HTTP header for the page and worker scripts. Add only
the exact approved direct provider, package download or runtime origins to
`connect-src`; leave it as shown for same-origin requests. A remote runtime
uses an explicit `wss://` origin. Do not add a wildcard or `unsafe-inline`.

```text
Content-Security-Policy: default-src 'none'; script-src 'self' 'sha256-gTZdrjH0v7pICPLJAyldxvxEAiga8vi77ftQ4Q6Qao8=' 'wasm-unsafe-eval'; worker-src 'self' data:; connect-src 'self'; frame-src 'self'; img-src 'self' data:; style-src 'self'; media-src 'self' blob:; font-src 'self'; base-uri 'none'; form-action 'none'; frame-ancestors 'none'; object-src 'none'
```

The script hash is for the trusted inline bootstrap in the opaque runtime
frame, not for the interpreter or package entry. `data:` in `worker-src`
lets that bootstrap create an in-memory module Worker. The frame applies
its own policy with no network access; the worker does not get app storage,
credentials or child Workers. The browser package test checks Wasm execution,
host calls and these denials with the header in place. If the trusted
bootstrap changes, get the new policy from the source with:

```sh
node --input-type=module -e 'console.log((await import("./web/hosting-policy.mjs")).hostingPolicy)'
```

The SQLite access-handle pool and the single-thread browser configuration
need no cross-origin isolation. If a separate engine configuration needs
shared memory, send `Cross-Origin-Opener-Policy: same-origin` and
`Cross-Origin-Embedder-Policy: require-corp`. Host dependencies on the app
origin or give each cross-origin dependency valid CORS or CORP headers as
applicable. Check `self.crossOriginIsolated` before use. These headers do not
enable a native runtime, and they change opener and embedding behavior.

## Serve a reviewed session package

Publish the runtime archive as a separate, optional static file such as
`/runtimes/session-<digest>.tar`. Serve the exact file as `application/x-tar`.
Use a same-origin URL, or restrict CORS to your Vis origin. Do not fetch it
from a boot script or include it in the gateway archive. Serve only the
release archive, not a test archive. Publish its SHA-256 digest through a
trusted release channel. A digest identifies bytes; it does not identify a
trusted publisher on its own.

1. Fetch the archive after the operator selects the runtime. Pass the Blob to
   `inspectRuntimePackage` from `/runtime-package.js`.
2. Show the descriptor and digest for review. Compare the digest with the
   trusted digest before you request approval. Do not approve it automatically
   because the inspection succeeded.
3. Pass the same Blob and the approved digest to `launchRuntimePackage`.
   Pass its runtime profile and MessagePort to the gateway. The launcher
   checks the archive again and starts a separate constrained Worker.
4. After a reload, start a new Worker with the same approved archive. Saved
   workspace files and gateway records remain in OPFS. Interpreter globals
   do not. `capture_state` and `restore` return `unsupported_op` in the
   reviewed browser package. The gateway does not replay submitted code.

The measured release archive is 17,305,600 bytes (7,032,809 bytes with
gzip level 9). It is a lazy download and has no effect on boot requests.
Use the digest of the bytes that the launcher receives, after any HTTP
content decoding.

See [browser runtime packages](BROWSER.md#approved-browser-packages) for
browser prerequisites, service limits and the browser asset sizes.

## Provider relay and credentials

Use a fixed HTTPS endpoint under `/broker/` on the same origin. Authenticate
the caller (for example with an `HttpOnly`, `Secure`, same-site session
cookie), check the exact `Origin` and authorize the route, provider and
account. Bind each relay endpoint to an approved provider endpoint. Accept only the
method and exact `x-vis-provider-path` values, including allowed queries,
that the provider operation needs. Never accept a caller-supplied host or
follow provider redirects to another endpoint. Rate-limit and bound bodies.
Stream SSE without buffering, preserve the provider status and content type,
and cancel the provider request when the caller disconnects.

The browser sends same-origin cookies to the relay, but not the gateway
bearer token or provider key. The relay adds its own provider authorization
and required vendor headers. Keep vendor credentials, OAuth exchanges and
refresh on the relay. Do not return or log these values. The static package
is not an authentication, OAuth or relay server. See [Provider access](BROWSER.md#provider-access)
for the optional control operations and preset limits.

For a direct connection, the provider must allow the exact page origin and
method on OPTIONS, and list the requested headers (such as `Authorization`,
`Content-Type` and vendor headers) in `Access-Control-Allow-Headers`. It must
also allow the origin on the actual response and expose response headers
that the client uses. Direct Fetch omits cookies and rejects redirects.
Where the gateway stops with its page, provider requests leave from the
page, not from the gateway worker. In Firefox, an aborted Fetch from a
worker that the Service Worker sees keeps its connection open. With an
HTTP/1.1 provider such as a local Ollama, six cancelled turns then block
the next turn. Where the shared worker outlives the page (Chromium), the
worker sends them, so they continue across a reload.
Do not configure `Access-Control-Allow-Credentials` for direct access. Do not
disable CORS or place a direct key in a public asset. The tests use loopback
endpoints; they do not prove vendor CORS or login.

## Startup, reload and limits

The durable launcher uses `start(token, true, provider, port)`. Call
`prepareReload(token, {timeout_ms: 5000, grace_ms: 2000})` from `page.js`
and await it before triggering a planned reload. Attach with the same
profile and `resumeScope`. A turn that has not saved a model step can park
and resume with the same ID; its provider request can run again. A killed
worker cannot run a drain. On reopen a new worker marks old attempts
interrupted, reports the affected turn as cancelled, and holds its queue
until explicitly resumed. The gateway does not replay tool side effects.

The page starts the gateway in a shared worker that has a name for this
tab. Chromium keeps the shared worker through a reload of its last page
(`extendedLifetime`). After an unplanned reload, call `start` with the
same token and profile: the page finds the same gateway, gives it a new
database worker and continues its turns and open Views. A store write that
was in progress during the reload can fail. Firefox and WebKit stop the
shared worker with its only page. There, the new gateway reports the open
turn as cancelled, as above. Without `SharedWorker`, the page uses a
dedicated worker with the same result.

The Service Worker is the HTTP router. It can stop when idle and find the
same gateway worker on the next request. While it has an open HTTP request,
the owner page sends a message every ten seconds. This keeps the router
active on browsers that stop idle Service Workers. The timer stops after
the last request ends.

Firefox gives the router 30 seconds (`dom.serviceWorkers.idle_timeout`)
after each Fetch event or message from a window. When that time ends with
open work, it gives 30 more seconds (`dom.serviceWorkers.idle_extended_timeout`)
and then stops the router. An open `respondWith` or response stream does not
extend this time. Without new events, a stream stops after about 60 seconds.
Each message from the owner page sets the first time again.

A browser can still stop the router, for example when the operator updates
or stops it. A Fetch response from that router can end even though the
gateway is still active. In the owner page, use `openEvents(path, options)`
from `page.js` to keep the same event reader through a router stop. It takes
the same options as Fetch and accepts only a same-origin `GET /v1/events` or
`GET /v1/attach` request. To close a Fetch event stream, abort its signal.
Firefox does not send a body cancel to the Service Worker, also when the
worker owns the stream. The gateway finds the closed stream at its next
heartbeat write, within 15 seconds. Until then a new router cannot activate.

For a planned worker update, call `start(token, true, provider, port,
{update: true})` from the owner. A new installed worker waits. The old one
stops new work and waits for pending turn and store writes before activation.
The page reopens the same OPFS database with the new storage worker. Pass a
fresh port if the provider uses an approved runtime package or local Worker.
If handoff does not finish in time, retry after the active work settles or use a
planned drain and reload. When upgrading from a release that does not support
this handoff, close its tabs first. Keep the owner page open while a turn runs.

| Code | Where it is reported | What to do |
| --- | --- | --- |
| `store-busy` | `start()` error `.code` | Close the owner tab before opening a second durable tab. |
| `store-generation-unsupported` | `start()` error `.code` | Use a compatible release or export from it. The launcher does not delete or upgrade the database. |
| `store-quota-exceeded` | `start()` error `.code` if SQLite or the browser identifies a full store | Free space and retry. |
| `store-unavailable` | `start()` error `.code` or API `error.type` (HTTP 503), including a write that hits quota | Check secure context, OPFS, storage policy and free space. Reopen after correcting the condition. |
| `gateway-busy` | Handoff error `.code` or API `error.type` (HTTP 503) during handoff | Wait or let the owner finish. |
| `gateway-unavailable` | `start()` error `.code` if the worker cannot start | Check the worker and asset integrity. |
| `runtime-unavailable` | Package launcher error `.code` and `.feature` | Use a supported browser or approved remote runtime. The browser does not start or jail native processes. |
| `tokenizer-unavailable` | Prompt inspection API | Stage the matching tokenizer files. |
| `training-unavailable` | Decision training API `error.reason` (HTTP 503) | Use the native edition with a configured trainer. The full browser edition can run inference, not training. |
| `voice-media-unavailable` | Browser loopback WebSocket refusal (HTTP 501) | Use the full edition's page MessagePort; static hosting does not provide a voice media relay. |

Clear site data only to reset the origin. This deletes stored sessions,
settings and keys as well as worker registrations. It is not a recovery
step for a failed upgrade. Back up supported sessions first.
