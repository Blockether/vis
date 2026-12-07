# Hosted Vis in a browser

This design does not require a Vis account or provider registration to run the
loopback check. Production login, hosting, and provider accounts are separate
work. Do not deploy the test identity or the test provider.

## Deployment

Use one HTTPS application origin, for example `https://vis.example.org`.
Publish one edition at `/`: `bin/web-package` or `bin/web-package --full`. Serve the
Service Worker scripts and the boot manifest with revalidation. Serve each
hashed WASM asset as `application/wasm` and cache it as immutable. Keep old
hashed files while old workers can still load them. Do not apply a second
content encoding to `openapi.json.gz` unless the response still supplies the
compressed bytes that the gateway expects. Serve HTML, JS, and WASM from
this origin; do not allow user-authored files or other apps on it. Use a
restrictive content security policy, including only the expected Fetch and
remote runtime origins. Verify the policy against Chromium before deployment.

Route `/auth/*` and `/broker/*` on the same origin to the application server.
The browser Service Worker owns `/v1/*`, `/healthz`, `/readyz`, and
`/openapi.json`. The static server must not proxy these paths to a native
Vis gateway. Give the worker its own random gateway token. Keep it separate
from the application session cookie and provider credentials. Keep this
token in memory; do not include it in a path, query, or deployment asset.

Use a separate origin for the identity provider and the model provider. A
runtime server is optional. Its `vis-runtime.v1` WebSocket must use TLS,
validate `Origin`, and accept a short-lived lease bound to the identity,
session and selected runtime. A browser page has no native file or process
authority.

## Application identity and provider sign-in

1. The application server starts OpenID Connect Authorization Code with PKCE.
   Store state, nonce, PKCE verifier, expected issuer and callback in a
   short-lived server-side record. Bind this record to the browser. Do not
   accept a return URL from the identity response.
2. The registered `/auth/callback` on the application origin consumes the
   record once. Exchange the code on the server. Validate issuer, audience,
   signature, nonce, and expiry before creating a session. Rotate the session
   on sign-in. Set an opaque `Secure; HttpOnly; SameSite=Lax` session cookie
   with no `Domain`; use a short lifetime. Reject broker POSTs unless the cookie
   is valid and `Origin` is the exact application origin. On sign-out revoke
   the session and the leases it issued.
3. Keep provider OAuth separate from application sign-in. The relay owns
   vendor callback, refresh, device polling, and account choice. Its browser
   capability replies contain only public instructions and status. Bind each
   flow, account, and provider preset to the application identity. Reject
   unknown, expired and replayed flow IDs.

Provider preset edits in OPFS update public metadata only. An HTTPS or
loopback preset URL does not grant a connection, store a key, or allow
requests to that URL. Only the exact profile that the host gives to the
worker can route a turn. A router request cannot select a different
profile or change the credential scope.

OPFS is per origin, not per login. The current static package has one OPFS
store on an origin and does not isolate different accounts on a shared
browser profile. Do not change accounts on the same origin without an
explicit data policy. Use separate browser profiles or origins until the
browser host partitions storage by account. Close the worker and sign out
before transfer of a device. Clearing site data removes local history and
keys. It is not a server-side backup.

## Relay, custody and limits

- Route each fixed `/broker/<name>` to one provider profile and an allow-list
  of methods and exact provider paths. Never forward a browser URL, `Host`,
  provider credential, gateway token, origin cookie or redirect. Validate
  the path, session, and account permissions before the provider request.
  Apply the same rules to provider-auth, MCP and extension operations.
- Keep provider keys and refresh tokens in the relay's secret store. Add the
  appropriate provider authorization on the server. Do not log request
  bodies, authorization, cookies, or provider replies. Set `Cache-Control:
  no-store`. Use a streaming reply with backpressure; abort the provider request
  when the client disconnects. Require TLS for all non-loopback origins.
- Start with a 1 MiB JSON control request and reply limit, a measured body
  limit for model input (including attachments), a connection timeout, a
  bounded idle time for streams, and an account concurrency cap. Enforce
  the limits on bytes as they arrive. Reject the request before forwarding
  if it exceeds the input limit. Keep OAuth redirects out of the model relay.
- For direct provider keys, require the user to select the provider and
  endpoint. Do not include a key in `config.js`. If the user opts in to
  keeping the key, `saveCredential` writes AES-GCM ciphertext to OPFS; the
  non-extractable wrapping key is in IndexedDB. The provider ID and exact
  endpoint are associated data. `loadCredential` only unlocks that profile;
  `forgetCredential` removes the saved ciphertext. Do not use the wrapped
  browser key for a relay profile. This does not protect against a script
  that can run on the application origin.
- Direct Fetch omits cookies and refuses redirects. The provider must allow
  the exact application origin, method and headers in its CORS preflight.
  Do not use a wildcard credentialed policy. The same-origin relay does not
  depend on provider CORS. Keep browser access and relay egress allow-lists
  separate. Do not use CORS as authentication.

## Background work

A Service Worker can be stopped between events. An interval is not a wake
source. Periodic Background Sync is discretionary: Chromium requires an
installed web app, permission and engagement, and does not promise a schedule.
One-off Background Sync retries on network recovery, not at a scheduled time.
Web Push can wake a worker without a tab where permission and an active push
subscription exist, but it needs a sender and the browser's push service.
Visible notification policy applies; it is not a silent timer.

The current SQLite owner is a Dedicated Worker attached to a page. A wake event
alone cannot reopen that worker when all tabs are closed. For an existing
subscription, the worker accepts the exact UTF-8 payload `vis-wake` and shows
one notification. It does not open the database or call a provider. Clicking
the notification opens the app origin. Vis checks missed due windows on
reattach. `node web/browser-wake.mjs` uses Chromium's local push dispatch in a
private profile with notification permission. It stops the worker and leaves
no Vis tab open before dispatch. It does not register with a real push service,
exercise delivery latency, or test a notification click.

A hosted service that needs guaranteed timers must run them on the server.
Background SQLite ownership, durable credential policy, and delivery
deduplication are prerequisites for autonomous browser work.

## Check the shape on loopback

```sh
VIS_BUILD_JOBS=2 bin/web-package
node web/browser-hosted.mjs
```

The fixture serves the static gateway and broker on one origin, and the
mock authorization and model endpoints on a second origin. It checks the
code, state and PKCE exchange, an HTTP-only session, broker refusals, one
streamed relay turn, and a direct turn after a wrapped-key reload. It has no
TLS, real OpenID Connect token validation, paid calls or account setup.

For the browser-to-native check, build `vis-micro`, run `bin/golden stage`,
and run `bin/web-test` (also called by `bin/check`). With the stage present it
runs `node web/e2e-hosted.mjs` and the native-backed rows in `web/REQUIRED`.
Set `VIS_BROWSER_REQUIRE_NATIVE=1` to make a missing stage fail the gate.
Run `node web/e2e-hosted.mjs` directly after staging. To use a different
private stage, set `VIS_BROWSER_RUNTIME_PACKAGES` to the home that contains
`runtimes/`, `VIS_BROWSER_NATIVE_RESOURCES` to the `resources/` directory,
and `VIS_BROWSER_SNAPSHOT_NATIVE` to the `vis-micro` path. The fixture checks
the text reply, the real jailed
tool, a View turn across an unplanned page reload, the attachment and
snapshot transfer, and a new turn on native Vis. In Chromium the shared
gateway keeps the View turn. In Firefox and WebKit the reload cancels it,
and the fixture answers a new View. Set `VIS_BROWSER_EDITION=full` for `vis`.

## Native host capabilities

A virtual session root names browser state. It is not a directory on the
user's machine. The browser does not open a local runtime package or expose
its name as an installed runtime. The optional WebSocket runtime handles the
configured tool. The separate workspace broker can delegate read requests; it
does not mount a directory in OPFS.

| Request | Browser without the host capability |
| --- | --- |
| `GET /v1/runtimes` | `200`, `{"runtimes":[]}` |
| Session suggest, file preview, open, and checked file references | `409 workspace-unavailable`, `Session workspace is unavailable.` |
| SDK file operations with a live lease and an existing session | `409 workspace-unavailable`, `SDK request refused` |
| SDK file operations with a live lease for an unknown session | `404 session-not-found`, public `No such session.` |
| `POST /v1/sessions/:sid/run` with a saved package pin | Public `409 runtime-package-unavailable` with the saved runtime ID and digest |

### Remote evaluation and workspace reads

The host can pair a `runtime` profile with one `language` and one WebSocket
URL. Direct `POST /v1/sessions/:sid/run` requires that the saved runtime ID
match that language. It uses a fresh evaluation lease with no browser
callbacks. A session with a saved package digest still returns `409` until
package binding is available. Without a paired host, an unpinned session
returns `503 runtime-unavailable`. The browser never installs a package.
The runtime peer must authorize each lease. The `browser_direct_context`
capsule supplies the opaque session ID only, and only to a peer that opts in.

If the host also sets `runtime.workspace` to a fixed same-origin broker path,
the browser can read runtime inventory and suggest files. SDK `read`,
`read_text`, `list`, `stat`, and `exists` require a browser SDK lease and an
existing browser session. No write operation or path grant is delegated. The
broker authenticates the application identity and maps the opaque browser
session ID to a workspace that was already approved on the host. A browser
session ID or root label is not evidence of approval. The broker grants only
its named capabilities and never accepts a caller-supplied host root.

The loopback fixture uses a private, locked `vis-micro` runtime package and
one pre-approved temporary workspace. Native Vis applies its existing
runtime jail and file checks. The browser has neither the native control
token nor the native SDK lease. A cookie bound to the fixture and the exact
loopback Origin are checked before the broker or socket accepts a request.
The fixture sends native evaluation replies through the runtime protocol; it
scripts the View host call separately. It does not test native callback
forwarding, checkpoint transfer or a guarantee of native process cancellation
on socket loss. A deployment must implement these controls in its remote
runtime adapter. It must not deploy this fixture as a public relay.

Filesystem picker, workspace writes, local Bash, and local inference remain
host capabilities. Pairing a runtime does not make these available. The
[engine probe](subsystems/inference.md#browser-engine-probe) does not change this limit.
The full web design keeps model execution and model bytes in a dedicated
Worker. A page owns microphone permission and audio output, not the
Service Worker or remote runtime.

## Snapshot and worker loss checks

Run `bin/golden stage` before `node web/browser-snapshot.mjs <path-to-vis-micro>`.
The check starts an isolated native fixture with the staged packages. It passes
a VISSNAP v3 session through the browser and back to the native gateway. It checks the digest refusal, replay of the import key,
new session and turn IDs, the assistant output and the attachment bytes.
The browser import accepts the common single-session subset of VISSNAP v3.
It does not restore Council or Activity state, a managed tree, external
attachment files, credentials, or filesystem grants. The body and the
store message each have a 16 MiB limit. The browser also accepts ATIF with
the same decoder as native Vis.

`node web/browser-turns.mjs --worker-loss` stops the Chromium Service Worker
during a remote tool call. Firefox and WebKit restart the private browser
profile during the same call. Reconnect writes one durable `turn.failed` event with
status `interrupted`, then updates SQLite. The fixture also repeats recovery
with the event committed and the turn row still running. All event IDs and
payloads before the interruption are unchanged, the terminal event is not
duplicated, and the tool does not run again.

Terminal turn details include the price split observed by the current Service
Worker for its most recent 256 starts. After restart or eviction, only the saved
total is available. The worker does not reprice saved tokens at current rates.

## Companion on loopback

Build the Companion web edition from `apps/vis-companion`. Do not edit the client. Pass the built
bundle to `node web/browser-companion.mjs <path-to-dist-web>` after
`bin/web-package --provider-test`. The fixture uses a private profile and
restricts the app to the loopback origin. The test page attaches the hosted
worker before it loads the Companion bundle. It records Fetch and
XHR status codes and does not serve the standalone Companion push worker.
A [Service Worker registration has one active worker per scope](https://w3c.github.io/ServiceWorker/#service-worker-registration-concept).
Serve one worker at the root of a hosted origin.

The Companion pairs with the gateway, reads a saved session, sends a text
turn, and clears LIVE. It creates a session, uploads a Markdown file and
sends a second turn. It submits a required View field and renders the reply.
A read verifies the attachment name and bytes. No gateway request goes to
the fixture HTTP server.

## Browser engines on loopback

Set `VIS_PLAYWRIGHT` to the absolute `playwright-core/index.mjs` path and
`VIS_BROWSER` to `firefox` or `webkit`. Without these options the fixtures
use Chromium with a private DevTools pipe. The durable store, worker loss, hosted launch,
push handler, Companion and browser-to-native checks run on Chromium 157,
Firefox 159 and WebKit 27.2.
The gateway worker can claim an uncontrolled document on the application
origin before the page connects its SQLite worker.

Only Chromium uses `ServiceWorker.stopAllWorkers` and
`ServiceWorker.deliverPushMessage` in these tests. The
[Playwright Service Worker controls](https://playwright.dev/docs/service-workers)
are Chromium-only. The portable restart opens the same private profile in
a new browser process. The Firefox driver removes the test registration
before restart. A browser process restart keeps OPFS, IndexedDB and persistent
cookies, not a tab's session storage. This checks saved state recovery, not
the same worker's exact termination sequence.

The portable wake check invokes the real gateway's push listener with
fixture event data. It verifies the notification and that the handler has
no store or provider effect. It does not exercise browser push delivery.
The [Push API](https://w3c.github.io/push-api/#receiving-a-push-message)
delivers such an event through a push service and a subscription.

Firefox needed a FetchEvent body fallback. Its worker can expose a body
to `arrayBuffer()` even when it does not expose a readable body stream.
The fallback applies the same byte limit before the request reaches Rust.

In the WebKit positive CORS test, the server can see the authorized `GET`
without a separate `OPTIONS`. The replay still verifies the actual origin,
protocol and authorization headers, the browser's CORS header filtering,
and the gateway's raw preflight response. WebKit follows a Service Worker
redirect to the correct URL but can report `Response.redirected` as false.
The replay still checks the exact raw 301, the opaque manual response, and
the final URL and status. These checks do not change the gateway response.

## Decisions before deployment

- Which HTTPS domain serves the app? Is each account on its own origin or do
  we first add account-scoped OPFS?
- Which OpenID Connect issuer, callback registration, and session policy do we
  use? Who is allowed to sign in?
- Where do the relay and optional runtime run? Who owns their credentials,
  allowed provider accounts, quotas, cost limit, logs and incident response?
- Do we need server-owned timers or optional notification delivery? Is a local
  browser's turn history sufficient, or do we need an explicit backup policy?

## Live voice transport

The full browser gateway admits live voice from the current authenticated
owner page. It issues a separate 15-second, one-use ticket on the session
route. The Service Worker checks the window and origin, and the host checks
the session, lease ID, expiry and keyed ticket tag. The page transfers its
media port directly; it does not reuse the inference or runtime port. The
page owns the microphone and audio output. Close, expiry and loss of the
owner stop playback and release the stream. See
[browser live voice](subsystems/inference.md#browser-live-voice).

A Service Worker cannot handle a WebSocket handshake or return HTTP 101.
The static full demo server returns HTTP 501 with error type
`voice-media-unavailable` on the live `/media` upgrade path. An HTTPS host
that serves the archive should return the same response there. It must not
log ticket subprotocol values. An ordinary HTTP media request without a
valid upgrade still returns `invalid-voice-ticket`. WebSocket clients
cannot read the rejection body through the browser WebSocket API.

There is no remote voice relay. Adding one needs an application server that
checks identity and origin, binds a short-lived lease to a live owner, and
bounds both directions with stop and disconnect handling. A static asset
host and a provider relay do not have that authority.
