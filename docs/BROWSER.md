# Vis in a browser

## Host it

From the repository root, build and serve the loopback fixture:

```sh
VIS_BUILD_JOBS=2 bin/web-package
node web/browser-turns.mjs --serve 8096
```

Open `http://127.0.0.1:8096/` in Chromium. Open **Start a chat with a
provider**, keep the prefilled profile, and select **Start chat**. Do not enter
a key. Send `Run a hosted text turn.` for the text reply. Send `Run the runtime
fixture.` for a reply based on the WebSocket tool result. Reload the tab, open
chat and select **Start chat** again to read the same session from SQLite in
OPFS. Send `Run the runtime fixture hold fixture runtime.` and select **Cancel
turn**. Stop the fixture with Ctrl+C.

This listener serves `target/web/` and supplies a test configuration, a
scripted relay and a scripted runtime. It does not evaluate source, contact a
vendor, or authenticate users. For the automated check in a private Chromium
profile, run `node web/browser-turns.mjs` after the same build.

For deployment, follow the [web hosting contract](WEB-HOSTING.md). Publish
`target/web/` as static files. To prefill chat, edit
`config.js` in the published package to export `chatProfile(location)`. Return the provider `id`,
`model`, `endpoint`, `style`, `relay` and, if used, the trusted `runtime` object
specified below. Do not include secrets. Deploy a separate authenticated relay
and remote runtime. The static files do not implement these services.

## Run and deploy

Run `bin/web-demo [port]` from the repository root. Open the loopback URL and
select **Start a chat with a provider**. Enter the preset ID and model. For a
direct connection, enter the key if the endpoint needs one. Enter an explicit
endpoint and API style for a custom provider. Select **Start chat**, then send
a message. The page uses the public gateway routes, including SSE and the
transcript. It does not implement a second turn engine.

`bin/web-package` builds the complete static site under `target/web/`.
Deploy it at `/` on a dedicated HTTPS origin. Loopback HTTP works for tests and
local use. Serve `.js` and `.mjs` as `text/javascript`, `.wasm` as
`application/wasm`, and `openapi.json.gz` as `application/gzip` **without** a
`Content-Encoding` header. The OPFS access-handle pool does not use
SharedArrayBuffer, so COOP and COEP are not required. Do not mount these workers
at `/` on an origin shared with other apps. The Service Worker scope is `/` and
includes the `/v1/` API. A static server must not route those paths to an
unauthenticated gateway behind it.

Publish the worker scripts and all their assets together. Serve stable worker
and WASM paths with `Cache-Control: no-cache` or `no-store`. Publish both
`pkg/boot-<hash>.wasm` and `pkg/routes-<hash>.wasm` from the same package as
`pkg/boot-assets.js`. Keep the old pair while a previous worker can still
request its route module. The page registers the worker with
`updateViaCache: "none"`. A new worker waits for the owner to hand over. Use
`start(token, true, provider, port, {update: true})` to check for an update.
Use `prepareReload(token)` from `page.js` before a planned reload so the
gateway can finish or park an eligible turn. A stopped worker cannot continue
a provider request. On reopen the gateway marks unplanned losses in SQLite;
it preserves pending turns and holds their queue. `POST
/v1/sessions/:sid/resume-queue` releases the hold and starts the next turn.
One page at a time owns the SQLite OPFS handles. A second page receives
`store-busy`. Clear site data only to remove all local state.

The page starts the worker that runs the Wasm gateway. Where the browser
has `SharedWorker`, this is a shared worker with a name for each tab. A small
Service Worker routes HTTP requests to that worker. It can stop while idle
and find the same gateway on the next request. Use `openEvents(path, options)`
from `page.js` in the owner page for a `GET /v1/events` or `GET /v1/attach`
stream that does not cross the HTTP router. It takes the same GET headers and
signal as `fetch` and returns a `Response`. Send attach controls with
`fetch`. `stop()` closes the gateway. For what a reload keeps, see
[hosting](WEB-HOSTING.md#startup-reload-and-limits).

The boot module handles authentication, health, readiness, and SSE attach.
The first request to a cold route, such as the session list, Settings, or admin
status, loads the route module once. The two modules share the gateway, memory and function
table; they do not have separate leases, stores or event streams. The boot
module keeps the automation timer so saved jobs can run before an automation
request. The provider worker loads its WASM module when the page requests turns. The
storage worker loads SQLite when a page requests durable storage. The YAML
codec and OpenAPI asset are loaded only when needed. Run `node web/sizes.mjs
--storage --turns` after packaging to measure the files separately.

## Editions

`vis-micro` has no local inference. Use `bin/web-package --full` for the
optional inference Worker and deploy `target/web-full` on its own origin.
`bin/release --with-web` makes both web archives with the two native archives.
See [release verification](RELEASE.md#web-archives) and [model staging](subsystems/inference.md#full-browser-speech).
The full edition can run batch speech, transcription and Laya decisions when
the pinned packs are staged. Live voice runs in the authenticated gateway
page with Parakeet and Pocket Alba. See [live voice](subsystems/inference.md#browser-live-voice)
for preparation, the page API and its limits.

## Provider access

The browser reuses the native preset styles and model codecs. Chrome tests use
scripted endpoints for Chat, Responses, Messages, Gemini, and Cloud Code. These
tests do not contact vendor domains, verify vendor CORS, or make paid calls.

A direct endpoint must accept the page origin and the exact headers on its
CORS preflight. HTTPS is required except for a loopback endpoint. Browser
local-network rules can also require the person's permission for loopback.
If the preflight or headers do not work, use a relay. Do not disable browser
security or put a provider key in client assets.

| Preset | Default wire style | Direct access from a browser | Login or relay needs |
| --- | --- | --- | --- |
| `openai` | Chat | Verify endpoint CORS and `Authorization`; no live check here. | Key, no OAuth redirect. |
| `anthropic` | Messages | Direct browser access is vendor opt-in. The gateway does not send its browser opt-in header. | Use a relay for the vendor endpoint; it adds the key and version headers. |
| `anthropic-coding-plan` | Messages | Not supported as a browser login. | Relay must own PKCE, refresh and subscription headers. |
| `openai-codex` | Responses | Not supported as a browser login. | Relay must own device or PKCE login, refresh and account routing. |
| `github-copilot` | Messages | Not supported as a browser login. | Relay must own GitHub device login, Copilot token exchange and client headers. |
| `zai` | Messages | Verify endpoint CORS and the Messages key/version headers; no live check here. | Pass key, no OAuth redirect. |
| `zai-coding-plan` | Messages | Verify endpoint CORS and the Messages key/version headers; no live check here. | Coding Plan key, no OAuth redirect. |
| `alibaba-coding-plan` | Chat | Verify endpoint CORS and `Authorization`; no live check here. | Coding Plan key, no OAuth redirect. |
| `alibaba-token-plan` | Chat | Verify endpoint CORS and `Authorization`; no live check here. | Token Plan key, no OAuth redirect. |
| `openrouter` | Chat | Verify endpoint CORS and `Authorization`; no live check here. | Key, no OAuth redirect in the browser host. |
| `ollama` | Messages | Allow the exact browser origin in `OLLAMA_ORIGINS`, and use a server with the Messages API. | Local, no OAuth. |
| `lmstudio` | Messages | Enable CORS for local serving and select a supported API style. | Local, no OAuth. |
| `antigravity` | Cloud Code | Not supported as a browser login. | Relay must own PKCE, refresh and project discovery. Supply the agreed project in the browser provider config. |
| `mistral` | Chat | Verify endpoint CORS and `Authorization`; no live check here. | Key, no OAuth redirect. |
| `opencode-go` | Chat | Verify endpoint CORS and `Authorization`; no live check here. | Key, no OAuth redirect. |

A relay is a fixed same-origin `/broker/<name>` endpoint. Configure it with
`BrowserConfig.set_provider_relay(url)` or the **Same-origin relay** field. The
browser sends a POST body and the exact provider path in `x-vis-provider-path`.
It does not send the provider key, host or a full provider URL. A relay must bind
its path to one provider endpoint, validate the request path and check the caller's
authentication; it must not forward arbitrary URLs. The static package does not include a relay server. Native provider behavior is
listed in [providers.md](subsystems/providers.md).

Set `pricing` on a browser provider profile to estimate USD for its usage.
Use `input`, `output`, and optional `cache_read` and `cache_write` rates per
million tokens. Optional `tiers` use an `above_tokens` input limit and rate
overrides. The browser does not download the native catalog or guess a price
when there is no profile rate. Estimates are saved with the iteration and turn.

### Snapshots

The durable browser can export a VISSNAP v3 file for a local session and its
stored turns. It writes the same typed payload and manifest as the native
store. The export removes the gateway token, the active direct provider key,
and values from credential fields in session settings. It cannot read relay
credentials or keys saved for other provider profiles. As on the native
store, export refuses managed session trees, Activity or Council history,
and attachments it cannot read from the database. The browser caps snapshot
export at a 16 MiB storage reply and a 16 MiB expanded document. Snapshot
import still needs the native gateway.

### Turn restart

The remote runtime lease can carry one evaluation and its host calls. The
runtime protocol can park an evaluation for a bounded time in the same live
worker. The browser does not restore that evaluation after a worker or tab
stops. A sealed idle state is not a suspended evaluation. A resumable lease
needs stable identity, an expiring handle bound to the turn and runtime,
and a record of host calls already committed. Do not retry an evaluation or
its host writes after loss of the lease.

A launcher can set `resumeScope` on its provider profile. Use a non-secret
scope for one provider account. Keep it across worker restarts and change
it when the account or credentials change. Do not copy it to a new account.
If the launcher cannot identify the account, omit this setting. The default
demo does not supply a scope.

An authenticated `POST /v1/admin/drain` stops new launches. After its
`timeout_ms`, the worker can park a plain text turn before the first saved
model step. It saves the same turn ID and its queue in OPFS. To start again,
replace or restart the worker and attach with the same scope and provider
profile within eight hours. The worker claims the checkpoint before it sends
another provider request. After the resumed turn lands, its queued turns can
run. A changed scope or profile interrupts the turn and holds its queue.
The worker does not restore tools, an active goal, a Council turn, or an
unplanned loss. Resuming a parked turn can repeat the provider request that
was in progress at drain.

### Optional relay capabilities

The same fixed path can accept JSON POST requests with
`x-vis-browser-capability`. The worker sends same-origin browser cookies, not
the gateway token or the browser provider key. The relay must authenticate the
person, check the origin and authorize each operation. Reject redirects. A
capability reply must be JSON and at most 1 MiB. Keep credentials, provider URLs
and reusable provider session IDs out of replies.

| Capability | Request | Reply |
| --- | --- | --- |
| `provider-auth` | `{op, provider_id, flow_id, input}`. The operations are `start`, `complete`, `poll`, `cancel` and `logout`. | `start` returns a public `flow_id`, `provider_id`, `kind` (`pkce` or `device`), `expires_at` and the public instructions for this flow. Other operations return `{status, message?, instructions?}`. |
| `provider-metadata` | `{op, provider_id}`. The operations are `models` and `limits`. | Return `{status, body}` with the provider HTTP status and JSON body for the requested native discovery or quota operation. The gateway returns only the public catalog or quota fields. |
| `mcp` | `connect`: `{op, scope, server}`. `call`: `{op, scope, server, connection, request}`, with a JSON-RPC `request`. | `connect` returns a caller-bound opaque `connection` handle and an optional catalog (`tools`, `resources`, `prompts`, `needs_auth`). `call` returns the JSON-RPC reply with the same ID. |
| `extensions` | `commands`, `keybindings` and `keybinding`: `{op, session_id, input}`. `reload`: `{op, workspace}`. | Return `commands` or `keybindings` arrays, a `result` value for `keybinding`, or `{loaded, failed, scopes}` for `reload`. |

Keep OAuth exchange, PKCE state, refresh and the provider callback in the
relay. The browser gateway forwards the public completion request only. For
MCP, map authorized scope and server names to approved Streamable HTTP
endpoints. The configured URL is a display label and is not sent to the relay.
Do not treat a scope, workspace label or session ID as proof of permission.
Set `metadata: true` in the provider profile to enable metadata. The relay
must map the requested provider and operation to an approved endpoint and
account. Without it, the browser lists configured models and reports quota
as unsupported or unavailable. The durable provider directory stores public
entries and route preferences. It does not activate another provider lease.

Only enable extension operations with `extensions: true` in the provider
profile. The relay owns installed extension authorization. No code loads on
the page through these routes. The Chromium fixture tests the relay envelopes,
not a vendor login, real extension package, or remote MCP server.

Direct keys stay in memory unless the person selects **Save key in this
browser**. The browser uses a non-extractable WebCrypto AES-GCM key in IndexedDB.
OPFS stores a random IV and authenticated ciphertext. The provider ID and
endpoint bind the ciphertext. No provider key goes in localStorage,
sessionStorage, a URL or Cache Storage. **Remove saved key** deletes the OPFS
copy. The key store does not protect against a script that runs on the same
origin or against a compromised browser. Use a dedicated origin and do not load
third-party scripts there.

## Remote session runtime

The browser never starts or jails a local runtime. A browser host can pass
`provider.runtime = { url, tool }` to `start()`. The tool is the `session.tool`
object from the runtime package descriptor; it names the model tool and its
source argument. Use `wss:` or loopback `ws:`. The remote host must verify the
WebSocket Origin and authenticate the client. The selected endpoint is never
part of model input or tool arguments. Browser HTTP and provider credentials do
not go to the runtime host.

The WebSocket subprotocol is `vis-runtime.v1`; each text message has one
`vis-runtime/1` JSON frame. The browser sends `hello`, `bind_tools` and `eval`.
If the peer advertises `session_context`, `bind_data` supplies the scoped
session context and an empty filesystem-roots list. If the peer advertises
`browser_input_views`, it can send `host_call` for `hitl.ask` during `eval`.
The gateway binds the session to the lease, bounds the wait and gives the
answer only to that call. It does not publish input values in the journal.
Set `runtime.council: true` and use a peer that advertises `browser_council`
to enable scoped Council calls during evaluation. This requires a session
with a project or a virtual workspace. The gateway picks the session and
activation. It permits Council and Subagents operations only in that scope.
These calls do not grant files, bind packages or expose general host callbacks.
Direct `/run` uses a separate fresh lease without callbacks and requires the
saved runtime ID to match `runtime.language`. The optional same-origin
`runtime.workspace` broker delegates read capability with an SDK lease where
required. It does not grant paths. The host owns session authorization and
runtime isolation; see `docs/HOSTED.md`. Closing or cancelling a turn closes its socket and any open input
View; the host must cancel execution on disconnect. The browser keeps no
remote checkpoint between turns, and reports `runtime unavailable` when a
configured tool has no runtime lease. The fixture checks this path with no
executable guest.

### Trusted Worker entry

A trusted launcher can attach a local runtime instead of a WebSocket. Set
`provider.runtime = { language, tool }` with the runtime ID and its session
tool descriptor. Do not set `url`. The opt-in `localRuntime(entry)` helper
in `local-runtime.js` accepts an approved same-origin module. Pass its `port`
as the fourth argument to `start(token, true, provider, port)`. Call its
`close()` when the launcher stops. Attach a new control port when the Service
Worker restarts. The helper is not part of boot.

The gateway worker sends `{type:"vis-runtime-open", protocol:"vis-runtime/1"}`
on the control port with two ports: the protocol port and a lifetime port.
The launcher starts one dedicated module Worker per lease and passes only
the protocol port in the same envelope. The module uses `hello`, `bind_data`,
`bind_tools` and `eval` with one JSON frame per message. It receives no
provider key or filesystem roots. The wire caps each frame at 1 MiB, each
eval at eight host calls, and output at 64 frames and 256 KiB. Output frames
must name the active block. The eval reply owns the saved output.

Closing an active lease sends a best-effort `cancel` and then `null` on the
protocol port. A `null` message on the lifetime port closes the lease from
either side. The launcher terminates the Worker on close, page loss, error,
or the lease deadline. The gateway worker also applies a request deadline.
A fresh lease starts with a fresh Worker. `web/browser-turns.mjs` tests the
transport with a toy runtime, including forced termination of a busy Worker.

This helper runs code on the app origin. Use it only for trusted entries.
It does not verify a package or isolate a worker from the app origin.

### Approved browser packages

Load `runtime-package.js` only when the user selects a package. Give
`inspectRuntimePackage(file)` a `Blob` or `File`. It returns `{descriptor,
digest}` without running the entry. Show the descriptor and bind the user's
approval to the returned SHA-256 digest. Give the saved digest and the same
file to `launchRuntimePackage(file, approvedDigest)`. The launcher verifies
the bytes again. Do not approve a new digest automatically.

The returned `{runtime, port, close}` is a session profile. Use
`start(token, true, {...provider, runtime}, port)` from `page.js`. Do not add a
runtime URL or broker workspace. Call `close()` when the page releases the
profile. Attach a new control port when the gateway worker restarts. The
host lists the approved runtime in `/v1/runtimes` and saves the package
version and digest on new sessions. It does not evaluate an old session with
another package, even when the runtime ID and version match. An old session
can still use text turns. The launcher reports `runtime-unavailable` with
`feature` for an unavailable role or feature. Extension roles, one-shot
install, persistent guest state and Council grants are not available here.

Use a file-only USTAR archive with `vis-runtime.json` at its root. List each
regular file other than the manifest in `browser.assets`, including the
entry. Do not include directory records, links, special files, archive
extensions, case aliases or unlisted files. Use the same archive bytes
when you reopen a session: the digest covers the exact archive, including
its manifest, file data and headers. This browser digest does not reuse an
installed native directory's mode-dependent digest. The host accepts an
archive of at most 128 MiB, a manifest of at most 256 KiB, an entry of at
most 8 MiB and another asset of at most 64 MiB. The per-profile lease
limit is four. A publisher can create an archive with `tar --format=ustar`
and an explicit list of regular files, without enclosing directories.

Each entry is a self-contained JavaScript module with no external imports.
The host starts one module Worker per lease from verified bytes. A trusted
prefix disables storage and child Workers before the entry runs. The
worker inherits the deny-by-default CSP of a frame with
`sandbox="allow-scripts"` and an opaque origin. The entry uses an in-memory
data URL because some engines cannot start an opaque module Worker from
a Blob URL. The URL does not fetch any resource. The host denies network
connections and external imports. It does not pass cookies, provider keys
or app storage. The host checks required features in the isolated Worker,
including optional `wasm-jspi`. The top-level native sandbox requests do
not give this worker any permissions.

The gateway worker sends `{type:"vis-runtime-open", protocol:"vis-runtime/1"}`
with a lifetime port. The launcher starts the Worker and gives it the
protocol port. It queues `{assets:{key:ArrayBuffer}}` before it hands the
other end of the protocol port to the gateway worker. The transferred
assets use the exact descriptor keys and exclude the active entry. After
initialization, the same frame, event, host-call and deadline limits apply
as for a trusted entry. A profile starts fresh guest memory for each lease.

Publish a browser interpreter as its own runtime package. Include a bundled
session module (loader, JavaScript glue and protocol adapter), the pinned
Wasm program, the standard library archive, dependency lock data and any
wheels that the default session needs. The module must load them from the
port's verified bytes. Do not use a CDN fallback or put those files into
the gateway boot bundle. `web/browser-runtime-package.mjs` proves the host
path with a toy runtime and no live model calls.

### Host a session interpreter package

Build the interpreter USTAR archive with `scripts/stage-pyodide.py` in the
runtime source repository. This is a separate session package, not part of
either browser edition. Serve the whole archive as a static file over HTTPS or local
loopback HTTP. Use `Content-Type: application/x-tar`. A deployment can place
it on the app origin or on an origin that permits the app to fetch it. For
repeat loads, use a URL that includes the archive digest. Do not fetch it
until the user selects the runtime. Do not unpack it on the server or serve
Pyodide from a CDN at run time.

Use the review and launch steps above. Select the reviewed runtime ID when
you create a session. The worker starts when a tool block first needs it. The
Worker receives its interpreter, standard library and SDK from the verified
archive over the port. Both `vis-micro` and `vis` use the same archive. If
JSPI is absent, launch reports `runtime-unavailable` with
`feature: "wasm-jspi"`; use a supported browser or the remote runtime path.

The `browser_session_memory` capability lets the gateway keep an idle worker
for its session. It keeps at most three idle workers per approved profile,
with the oldest idle worker closed first. A lease is temporary: expiry,
loss of the page, cancellation or a restart can clear its memory. No other
session gets that memory. Capture and restore return `unsupported_op`. The
host does not replay submitted code: a block can publish an Activity, write
files, or ask for input. Such effects must not run again on reload. Saving a
session does not save interpreter state. A direct `/run` uses a separate
worker without host calls. The worker's own filesystem is temporary.

The gateway binds only the services that the peer advertises and the host
supports. The gateway worker uses the session and block from the lease. A
request cannot select another session or add a permission. In model turns:

| Service | Browser support |
| --- | --- |
| `session.ask_form` | SDK input View; no native callback validator. |
| `session.live` | Inline View open, state, patch and close; no callbacks or global Views. |
| `activity-publish` | One presentation per active block. The final state is saved with the turn. |
| `session.setting`, `session.read` | Public built-in scalar settings and current session metadata. No secret or extension value. |
| `session.write`, `session.show`, `session.edit`, `session.ls`, `session.grep` | UTF-8 files in the session's OPFS sidecar. Relative paths only. 128 files, 128 KiB each. One path per listing, literal grep and bounded results. No native mount, wildcards or page cursors. |
| `session.attach`, `session.list_attachments`, `session.get_attachment`, `session.read_attachment` | Bounded passive bytes and saved tool attachments of the same session. No path, App, external reference or model-only audience. |
| `council.read`, `council.get`, `council.threads`, `council.members` | Read access uses the normal Council settings and group membership. No child launch. |

The workspace is not a host mount or a snapshot of a native workspace.
Like a native export, a browser session export does not include workspace
files. Deleting a browser session removes its private files and closes its
interpreter. It does not remove files from another session.
The gateway does not supply a process, socket, native thread, native wheel,
interpreter checkpoint, or memo host. An unbound worker call returns
`unsupported_op`; a bound call for a feature the browser cannot provide
returns `host-service-unavailable`. See [hosting](WEB-HOSTING.md#serve-a-reviewed-session-package).

To run the loopback test, build the chosen browser edition, then run:

```sh
VIS_BROWSER_SESSION_PACKAGE=/path/to/session.tar node web/browser-session-package.mjs
```

Set `VIS_BROWSER_EDITION=full` for `target/web-full`. Use `VIS_BROWSER=firefox`
or `VIS_BROWSER=webkit` with `VIS_PLAYWRIGHT` set to the absolute
`playwright-core/index.mjs` path. Set `VIS_BROWSER_EXPECT_JSPI=0` to check a
browser without JSPI. For the SDK checks, stage the test-only
archive with `--sdk-tests` and set `VIS_BROWSER_PACKAGE_SDK_TESTS=1`. Do not
serve the test archive in a deployment. Set `VIS_BROWSER_PACKAGE_WORKSPACE=1`
and `VIS_BROWSER_PACKAGE_VIEWS=1` to exercise the newer service bindings. Use
`--sdk-engine-tests` and `VIS_BROWSER_PACKAGE_ENGINE_TESTS=1` to run the
native SDK suite. The native suite requires process and
socket services; its result is separate from the browser SDK subset.

An older build ran the gateway in the Service Worker. With stock
preferences, Firefox stopped that worker 60 seconds after its last event,
and the SDK stream ended after `running-block`. The gateway now runs in a
worker that the page owns. The router gets a message every ten seconds
while it has an open request (see [hosting](WEB-HOSTING.md#startup-reload-and-limits)).
With stock preferences, the unchanged SDK subset passed all 27 cases in 3 runs
for each edition in Firefox 159.0 (Playwright 1572), Chrome for Testing
159.0.8154.6 and WebKit 27.2. A Firefox SDK run took about 140 seconds.
`browser-worker-lifetime.mjs` with `VIS_BROWSER_IDLE_SECONDS=600` and
`VIS_BROWSER_HOLD_SECONDS=130` passed once for each edition in each
browser. It runs a turn after 600 idle seconds, holds a silent turn for
130 seconds with a Fetch stream and an owner stream, and replaces the
router during a third turn. Each stream gave the turn once and in order.
Without the pulse, Firefox closed the Fetch stream in the 65-second hold.

### Measured browser assets

Sizes are raw and gzip bytes before and after the service bindings, with
the same release toolchain. Use `node web/sizes.mjs --turns` for micro.
Add `--full` for the full edition. The base is `f476d86d`.

| Asset (raw / gzip) | Micro before | Micro after | Full before | Full after |
| --- | ---: | ---: | ---: | ---: |
| Boot total | 1,067,411 / 396,087 | 1,067,299 / 396,013 | 1,117,261 / 412,780 | 1,117,149 / 412,709 |
| Lazy route Wasm | 1,666,647 / 536,202 | 1,666,647 / 536,200 | 1,677,564 / 539,945 | 1,677,564 / 539,935 |
| Lazy turn Wasm | 4,101,926 / 1,417,022 | 4,163,160 / 1,439,406 | 4,186,483 / 1,446,823 | 4,247,725 / 1,469,211 |
| Lazy turn bindings | 38,401 / 7,165 | 38,401 / 7,166 | 42,103 / 7,498 | 42,103 / 7,498 |
| Lazy package launcher | 13,100 / 4,509 | 13,100 / 4,509 | 13,100 / 4,509 | 13,100 / 4,509 |
| Lazy reviewed runtime archive | 17,305,600 / 7,032,703 | 17,305,600 / 7,032,809 | 17,305,600 / 7,032,703 | 17,305,600 / 7,032,809 |

Boot gzip decreases by 74 bytes in micro and 71 bytes in full. The added
services are in the lazy turn Wasm, not the boot Wasm. The runtime archive
is separate from both editions. Do not fetch it until the operator
selects it. See [the SDK receipt](../tests/sdk/receipts/browser-pyweb2.json)
for browser and edition results.

### Inline tool attachments

A peer that advertises `browser_tool_attachments` can issue a `host_call`
with service `attachments.publish` while `eval` is active. Set `call` to
that eval's `block`. The payload is `{media_type, filename?, base64}`. The
gateway accepts passive image and audio types, plain text, or opaque bytes.
It accepts at most 128 KiB per file, eight files and 512 KiB per iteration.
The gateway picks the ID and binds the attachment to the active tool call
and iteration. It does not accept paths, references, or audience overrides.
It saves bytes with the iteration when the eval settles. Tool events only
carry descriptors. Read bytes through the authorized iteration attachment
route, not a local file link. Direct `/run` has no host calls.

### Prompt inspection

A configured session runtime can report the browser's standing system
message through `/v1/sessions/:id/prompt`. It uses the actual browser
prompt and the native o200k_base tokenizer. It does not read native
workspace guidance or predict live turn messages. `/context` uses the real
browser session and saved scope. It does not claim a native jail or host
paths.

To stage the optional vocabulary, set `VIS_BROWSER_TOKENIZER_FILE` to
`tokenizer/o200k_base.tiktoken` from a native release before `bin/web-package`.
Serve `tokenizer/o200k_base.tiktoken` and `tokenizer/categories.txt` from the
same origin. The turn worker fetches neither file until prompt inspection.
It verifies both file digests and returns `tokenizer-unavailable` if an
asset is missing or invalid. It does not send prompt text to a service.

## Scope

`bin/web-test` runs a real browser with a private profile and ephemeral loopback
ports. It tests storage recovery, worker update, a short scripted soak, durable
settings, journal replay, a fixed relay, a remote runtime, and the chat form
and wrapped key after a page reload. Run it with `VIS_BROWSER=firefox` or
`VIS_BROWSER=webkit` and `VIS_PLAYWRIGHT` set to the absolute
`playwright-core/index.mjs` path to check the other engines. See [the
browser soak](SOAK.md#browser-soak) for the 30-minute Chromium runs in
both editions. For each of
five provider styles, it tests a public turn, cancellation and queue recovery.
The same test does not use a production provider, runtime, browser profile,
or the real gateway.

The browser worker uses the same generation-27 turn, iteration, attachment
and pending queue tables as native. It stores inline turn attachments, usage
tokens, App Views, and scoped View events in OPFS. It does not restore an
open Input View or its runtime. It does not resolve local attachment paths. The browser adapter
supports one configured provider and model at a time.

The durable worker checks automation timers while it is active. On reattach,
it checks timer times from the last saved pass, up to 24 hours back. The
browser does not guarantee that a stopped worker will wake for a timer. It does not
execute native automation callbacks. With Council enabled in the runtime profile, the worker can admit a child
and run it using the configured model and runtime. It binds the parent's
model input, checks the child budget, and waits for active children before
accepting a final answer. A worker restart cancels orphaned children; it does
not restore their live tasks. The fixture checks one delegated verification
from start through result, the leader's final-answer gate, and durable history.
The browser binds standing and visible goal context to a turn. It saves
`/goal` transitions and model usage in OPFS and applies iteration budgets.
During evaluation, a peer that advertises `browser_goals` can call
`update_goal` with `{status:"complete"}` or `{status:"blocked"}` for the
lease's active goal. Browser-owned slash commands do not call a model. `/cd`
reports the current label but cannot change a browser filesystem root.
`/reload` needs an approved extension relay. `/test` and `/net-probe` return
typed unavailable replies because the browser has no native test or network
filter host. The inline attachment and prompt inspection paths do not grant
native runtime or file access. See [BROWSER-COMPAT.md](BROWSER-COMPAT.md) for
the recorded route gaps.
`bin/web-package` builds web `vis-micro`. The browser `vis` target is the
same gateway with a model layer that loads on request. The isolated
[engine probe](subsystems/inference.md#browser-engine-probe) does not enable local
inference or ship a full bundle.
