# Model providers

The gateway owns model routes, credentials, quotas, retries, and event order.
`vis-providers` builds requests and reads responses without a socket, file,
process, or clock. Model APIs are separate from the gateway wire contract.
The recorded wire captures are in `tests/providers/`.

## Decision

Use the small `vis-providers` crate with host ports. Do not link the Codex
workspace crates. They do not give the other provider adapters or the Vis
fleet and quota policy. The tested Codex dependency graph also did not build
for the browser target. Use that code as protocol evidence, not as the
source of gateway behavior.

`vis-providers-native` has its own HTTP/1.1 client on rustls with ring.
Hyper is only a test dependency. It streams bytes without an automatic
redirect or decompression. It sends a bodyless `GET` again once when a reused
socket closes before the response. The small HTTP/2 client in `src/h2.rs`
serves APNs, not model requests.
Only Codex needs a WebSocket. The native `ws` feature enables the model
driver's `websocket` feature. A host that joins its own WebSocket port must
enable `vis-model/websocket` to use `ModelDriver::with_websocket`. The stock
releases use HTTP/SSE. See
[release size probes](../deps/vis-providers-native.md).

The ChatGPT backend keys its prompt cache on the `session-id` header, not on
`prompt_cache_key`. Codex HTTP requests send the cache key in both. A caller
header wins. Without the header, a repeated 43,000-token prefix had no cache
hit; with it, 43,008 tokens were read from the cache. The Codex backend can
send an SSE stream without a `Content-Type` header. The driver reads a
requested stream as SSE unless the response says JSON.

A browser host can implement `HttpPort` with Fetch. Do not send credentials
to an origin that the host does not trust. Check CORS, required request
headers and response header access first. Browser WebSockets cannot set the
required Codex headers. Use a host that can set them, or use the authorized
HTTP path. The browser relay supplies a Fetch transport. Stock OAuth and direct
WebSocket authentication still require a trusted native host.

## Prompt cache keepalive

The native host keeps the prompt cache alive while a turn waits. The route
must use the explicit-breakpoint cache policy and report cache reads or writes.
The warmer sends the same prompt and tools to the same route with one output
token. It does not retry or fall back. It skips Responses, server-thread
requests, and budget thinking, which needs a larger output budget. A changed
endpoint or account cancels the replay.

Each warm is due after 90 percent of the cache TTL, at least 10 seconds
before expiry. A late timer or an expected saving below USD 0.05 stops the
warmer. A real request, a new turn, cancellation, and session release stop
older warms. The window is 60 minutes from the last real reply. A warm runs
only while the turn runs; there is no setting.

Vis records a warm with the next saved model iteration. It adds the charge
to the turn total, not to the model iteration cost or token count. ATIF
shows a separate `is_cache_warm` step. A warm does not emit turn events.

## Provider inventory

`T`: implemented and tested offline for the behavior named. `Live`: an
account, a subscription seat, a local model server, or a supported browser
origin is necessary for the remaining check. `Gap`: not implemented or partial,
with the boundary named below. `—`: not applicable. IDs in
this table are the 15 Vis picker registrations.

The inference request test checks method, URL, normalized header names,
header values, and the complete JSON object. The test removes the native
SSE transport header `accept-encoding: identity` after checking its value.
Unless the table gives a different rule, remove a final slash from the base,
then append the wire path and use `GET /models` for discovery. A configured
nondefault base wins over a base from a credential lease. An explicit
model style wins over the provider style.

| ID | Inference base and dialect (`T` for basic request) | Auth and headers | Catalog, limits and pricing | Provider-specific behavior |
| --- | --- | --- | --- | --- |
| `openai` | `https://api.openai.com/v1`, Chat; optional Responses | `T` Bearer, `OPENAI_API_KEY` | `T` models.dev; `Live` live `/models`; `T` request/token rate headers; no dedicated quota | `T` common Chat events and Responses cache/replay codecs; no Codex account header |
| `anthropic` | `https://api.anthropic.com/v1`, Messages | `T` `x-api-key`, `anthropic-version: 2023-06-01`, `ANTHROPIC_API_KEY` | `T` models.dev and rate headers; `Live` live discovery and count endpoint | `T` signed thinking, one-hour rolling markers, tool fragments, and Threads cursor miss and replay; `T` default server-side refusal fallback request and serving-model decode; `T` refusal trace and billed serving model; `T` restore a thread across gateway restarts (`prompt-cache.py --threads`) |
| `anthropic-coding-plan` | Same as Anthropic | `T` PKCE callback, saved token, refresh; Bearer CLI headers and identity for `sk-ant-oat` | `T` Anthropic prices and quota parser; `Live` subscription `/api/oauth/usage` | `T` cache TTL and OAuth preamble; same Messages limits as above |
| `openai-codex` | `https://chatgpt.com/backend-api/codex/responses` | `T` device grant, saved account and token, Bearer and `chatgpt-account-id`; `T` isolated OAuth exchanges; `Live` provisioned stock client | `T` `/codex/models?client_version=1.0.0` and slug shaping, retail OpenAI pricing, quota pools and headers; `Live` reset with a live account | `T` SSE, encrypted reasoning, cursor and fast-tier codecs; `T` offline WebSocket continuation; `Live` vendor and account; stock releases use SSE |
| `github-copilot` | `https://api.individual.githubcopilot.com`; `/v1/messages`, root Responses or Chat | `T` lease Bearer, editor/integration, origin, vision and caller overrides; `T` device login, saved GitHub token and cached inference lease against loopback; `Live` live seat and lease renewal | `T` root `/models` capabilities and endpoint filters; `Live` seat quota and pricing | `T` route suffix and forced SSE for public seat hosts; `T` Enterprise Server realm and fake Keychain port |
| `zai` | `https://api.z.ai/api/anthropic/v1`, Messages | `T` `x-api-key`, `ZAI_API_KEY` | `T` models.dev; `Live` live models; no Pass quota report | `T` common native tool blocks; `T` GLM effort selection; `Live` image behavior |
| `zai-coding-plan` | Same as Z.ai | `T` separate `ZAI_CODING_API_KEY`; do not reuse Pass key | `T` pricing alias `zai`; `Live` `/api/monitor/usage/quota/limit` | `T` common Messages; `T` GLM thinking and quota parser; `Live` seat usage gates |
| `alibaba-coding-plan` | `https://coding-intl.dashscope.aliyuncs.com/v1`, Chat | `T` Bearer, `ALIBABA_CODING_PLAN_API_KEY` | `Live` plan model data; `/models` does not prove auth; no quota API | `T` common Chat; `Live` reasoning echo and multimodal capabilities by model |
| `alibaba-token-plan` | `https://token-plan.ap-southeast-1.maas.aliyuncs.com/compatible-mode/v1`, Chat | `T` separate `ALIBABA_TOKEN_PLAN_API_KEY` | `T` `/models` auth status without quota, Qwen3.8 Max seed; `Live` live model data and pricing | `T` common Chat; `Live` reasoning, image and DeepSeek variants |
| `openrouter` | `https://openrouter.ai/api/v1`, Chat | `T` Bearer, `OPENROUTER_API_KEY` | `T` live catalog shaper, architecture, price and `/key` quota parser; `T` public cold read, disk cache, and stale refresh | `T` common Chat and reasoning echo; `Live` model-specific content filters and image support |
| `ollama` | `http://localhost:11434/v1`, Messages | `T` `x-api-key: ollama`, no user key | `T` model request path `/v1/models`; `Live` real model metadata and liveness; no paid quota | `T` no explicit cache; `Live` local thinking behavior |
| `lmstudio` | `http://localhost:1234/v1`, Messages | `T` `x-api-key: lmstudio`, no user key | `T` host `/api/v0/models`, loaded and maximum context shaping; no paid quota | `T` no explicit cache, Vis sampler fields; `Live` local thinking behavior |
| `antigravity` | `https://daily-cloudcode-pa.googleapis.com/v1internal:generateContent`, wrapped Gemini JSON | `T` Bearer and Cloud Code user agent; `T` pasted PKCE redirect and user info against loopback; `Live` live sign-in and refresh; secret only in `VIS_ANTIGRAVITY_CLIENT_SECRET` | `T` project/catalog and pool shaping; `Live` live project onboarding, pricing and quota | `T` thought signatures and call IDs on Gemini parts; `Live` Cloud Code entitlement and refusal variants |
| `mistral` | `https://api.mistral.ai/v1`, Chat | `T` Bearer, `MISTRAL_API_KEY` | `Live` models.dev and live `/models`; no quota endpoint | `T` common Chat; `Live` vendor-specific reasoning and media |
| `opencode-go` | `https://opencode.ai/zen/go/v1`, Chat or Messages for selected Qwen/MiniMax | `T` style-specific key header, `OPENCODE_API_KEY`; `T` stable `x-opencode-session` in Chat and Messages | `Live` live `/models`, prices and `/usage` for rolling, weekly and monthly windows | `T` request shapes for both paths; `Live` reasoning and media by model |

### Copilot sign-in sources

Use `VIS_COPILOT_ENTERPRISE_DOMAIN` for a trusted GitHub Enterprise Server
hostname. Set it in the gateway process, not in project configuration. Sign
in again in that realm. Its device code, token poll, and lease exchange go to
that realm, and its saved sign-in is separate from the public GitHub sign-in.
A public sign-in, environment token, or Keychain item cannot be reused for
Enterprise Server. The gateway rejects lease hosts outside the selected
realm. The fallback is `copilot-api.<domain>`. Enterprise Server quota is
unsupported; the gateway does not send its token to public GitHub.
Enterprise Cloud still uses public sign-in and the business seat endpoint.

On macOS, set `VIS_COPILOT_KEYCHAIN` to the absolute path of a Keychain if the
gateway can read the existing Copilot CLI item there. The gateway looks up
service `copilot-cli` and account `github.com` only after a saved sign-in and
the token environment variables are unavailable. It caches a hit or miss for
60 seconds. It never writes the item or copies the token into Vis storage.
Logout removes only the saved Vis sign-in. Remove the external source if you
want the gateway to stop using it. The tests use a fake Keychain port and a
loopback Enterprise Server script, not a real Keychain or GitHub account.

### Recorded provider wire fixtures

The fixtures in `tests/providers/` hold recorded request captures and shared
response vectors. They are not simulated vendor replies. The request
comparison checks the URL, headers at the codec boundary, and JSON bytes after
key sorting. Secret header values are masked. The native SSE transport header
`accept-encoding: identity` is checked separately. Cloud Code uses the same
generated request UUID on both sides. The request cases include string and
block system messages, and JSON object and schema output on Chat and
Responses. The response counts are references to shared dialect or classifier
vectors. They are not independent recordings from each vendor. The tests run
offline. No token, account, model server, or live provider is required.

| Preset | Requests | Exact | Response vectors | Sign-in proof |
| --- | ---: | ---: | --- | --- |
| openai | 17 | 17 | 2 Chat + 3 limit | API key, loopback |
| anthropic | 10 | 10 | 1 Messages + 6 limit | API key, loopback |
| anthropic-coding-plan | 10 | 10 | 1 Messages + 6 limit | PKCE, loopback |
| openai-codex | 17 | 17 | 1 Responses + 1 limit | Device code, loopback |
| github-copilot | 44 | 44 | 2 Chat + 3 limit, 1 Messages + 6 limit, 1 Responses + 1 limit | Device code and lease, loopback |
| zai | 17 | 17 | 1 Messages + 6 limit | API key, loopback |
| zai-coding-plan | 17 | 17 | 1 Messages + 6 limit | API key, loopback |
| alibaba-coding-plan | 17 | 17 | 2 Chat + 3 limit | API key, loopback |
| alibaba-token-plan | 17 | 17 | 2 Chat + 3 limit | API key, loopback |
| openrouter | 17 | 17 | 2 Chat + 3 limit | API key, loopback |
| ollama | 10 | 10 | 1 Messages + 6 limit | No sign-in, loopback |
| lmstudio | 10 | 10 | 1 Messages + 6 limit | No sign-in, loopback |
| antigravity | 8 | 8 | 1 Gemini core, 2 Google quota errors | PKCE, loopback |
| mistral | 17 | 17 | 2 Chat + 3 limit | API key, loopback |
| opencode-go | 27 | 27 | 2 Chat + 3 limit, 1 Messages + 6 limit | API key, loopback |

The Z.ai rows include seven GLM effort cases each from the recorded router
cases. On these models, enabled thinking retains earlier thinking with
`clear_thinking: false`. Disabled thinking omits the field. This verifies
the request option, not replay of earlier turn history.

The Cloud Code adapter omits image parts. The public Gemini
endpoint can still send `inlineData`. The Cloud Code capture does not prove
live image support.

The stage also runs the pinned cancellation checks with no network. Rust
uses the staged stream requests for all 18 preset and dialect pairs. It
checks that the transport stays open until cancel, that cancel drops the
pending request before headers, and that cancel closes the body after
headers. This does not test a browser abort or a live server.

The Chat cases compare text and tool call deltas. The Messages case compares
visible text, thinking progress, and settled usage. The last usage record
wins, so an output-only record reports zero input tokens. When a reply has a
thinking block but no thinking count, the model driver subtracts the visible
output from the total with the release's `o200k_base` tokenizer. Native and
browser hosts share that tokenizer with prompt inspection and load it only on
demand. Without that sidecar, no estimate is available. The staged model test
uses `VIS_TEST_O200K` set to the path of the pinned `o200k_base.tiktoken` file.
The Gemini core case compares the complete signed replay request,
without a synthetic tool result. The Responses case compares text, reasoning,
usage, and cost for fixed test rates. Two Google quota errors compare category,
retryability, and delay. Ten shared header cases compare request, token, and
unified rate windows across Messages and OpenAI-compatible dialects. Eight
shared retry plans compare the effects of budget, rate hints, and policy.
Date-form `Retry-After` uses the normal retry ladder. The default fleet has
no configured requests-per-minute or tokens-per-minute budgets. Header
windows and a local retry budget are not such gates.

The router records `llm.routing/provider-fallback` after it spends its
429 retry budget or leaves a provider on a transient 5xx. It records
`llm.routing/model-fallback` when it excludes an unsupported model and tries
another model. The recorded cases are 429 (`Retry-After: 1`), 503, 529, and
400 (`model_not_supported`). Compare `tests/providers/routing.json`, then read
`llm_routing_trace` on a settled native iteration. The browser uses the same
trace fields, but a browser credential profile allows only one provider and
model. It can record a serving-model fallback from that provider, not a
router-initiated provider swap. A provider swap is not a `provider.retry` event.

The OAuth stage runs the pinned refresh and error projection with an in-memory
credential store and a refused grant. It checks the stored fixture
`tests/providers/reauthentication.json`. The native loopback test expires a
credential after the first visible delta. It checks that Vis does not replay
the partial turn. The next request receives a refused refresh without sending
a model request. The status shows `rejected` and the turn emits
`iteration.error` with the typed sign-in error. A new PKCE sign-in replaces the
rejected account and the next stream uses the new token. Logout removes the
saved Vis credential, as in the pinned providers. The refused refresh covers
the reply to an expired or revoked grant. Neither the gateway logout nor this
test sends a remote revocation request.

There is no live proof in this table.

### Offline evidence by preset

A cell names its test by the key below. A codec test proves only the dialect,
not the vendor account or model. `Open` means no offline proof for this preset
and feature. `N/A` means the pinned preset does not have that feature.

| Preset | Text | Tools | Streaming | Reasoning | Images in | Images out | Audio | PDF | Cache marks | Usage/cost | Limits/quota | Sign-in kind |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| openai | P | P | S | Open | I | O | M (Chat) | M | Open | P | L (headers) | key (P) |
| anthropic | P | P | S | A | I | Open | Open | M | C | P | L (headers) | key (P) |
| anthropic-coding-plan | P | P | S | A | I | Open | Open | M | C | P | Open | PKCE (AU) |
| openai-codex | P | P | S | R | I | O | Open | M | Open | P, F | L (quota) | device (AU) |
| github-copilot | P | P | S | Open | I, G (header) | Open | Open | M | Open | P | Open | device (AU) |
| zai | P | P | S | E | I | Open | Open | M | Open | P | Open | key (P) |
| zai-coding-plan | P | P | S | E | I | Open | Open | M | Open | P | L (key rejection) | key (P) |
| alibaba-coding-plan | P | P | S | Open | I | O | M (Chat) | M | Open | P | Open | key (P) |
| alibaba-token-plan | P | P | S | Open | I | O | M (Chat) | M | Open | P | K (key probe) | key (P) |
| openrouter | P | P | S | H | I | O | M (Chat) | M | Open | P | OR (key probe) | key (P) |
| ollama | P | P | S | Open | I | Open | Open | M | N/A | P | N/A | none (P) |
| lmstudio | P | P | S | Open | I | Open | Open | M | N/A | P | N/A | none (P) |
| antigravity | P | P | JSON (S) | Q | Q | Open | M (Cloud Code) | M | Open | P | L (quota) | PKCE (AU) |
| mistral | P | P | S | Open | I | O | M (Chat) | M | Open | P | Open | key (P) |
| opencode-go | P | P | S | Open | I | O (Chat) | M (Chat) | M | Open | P | OG (quota) | key (P) |

- **P**: `tools/e2e/live-providers.py --presets`. This is the loopback mode.
  It uses a fixture model and checks the usage and cost of each turn, not
  the price of a real model. OAuth here uses a synthetic endpoint credential.
- **S**: `vis-providers-native/tests/model.rs::text_and_tool_turns_over_all_five_styles`.
- **A**: `vis-providers/tests/provider_wire.rs::messages_keeps_the_hidden_thought_signature`.
- **R**: `vis-providers/tests/codecs.rs::responses_separate_summary_parts_and_fill_missing_deltas_once`.
- **E**: the GLM cases in `vis-providers/src/reasoning.rs::reasoning_wire_cases`.
- **H**: `vis-providers/tests/codecs.rs::chat_preserves_content_and_emits_verbatim_fragments`.
- **Q**: `vis-providers/tests/gemini.rs::multimodal_request_and_signed_tool_replay`.
- **I**: `vis-providers/tests/codecs.rs::replay_and_image_wires_use_the_same_canonical_turn`.
- **O**: `vis-providers/tests/codecs.rs::provider_images_accept_only_complete_inline_raster_output`.
- **M**: `vis-providers/tests/media.rs::binary_parts_use_each_providers_wire_shape`.
- **C**: `vis-providers/tests/codecs.rs::cache_marks_the_shared_system_and_three_transcript_tails`.
- **F**: `vis-providers/tests/codecs.rs::codex_speed_changes_wire_and_price_for_only_that_preset`.
- **G** and **K**: `vis-providers/tests/fleet.rs`, tests
  `copilot_uses_wire_specific_paths_and_transcript_headers` and
  `alibaba_token_plan_checks_key_without_claiming_quota`, respectively.
- **L**: `vis-providers/tests/fleet.rs::quota_pool_lowest_and_codex_spark_are_not_guesses`.
- **OG**: `vis-providers/tests/fleet.rs::quota_rows_without_display_value_are_dropped`.
- **OR**: `vis-providers-native/src/routes/openrouter.rs::catalog_refresh_is_public_and_auth_checks_the_key`.
- **AU**: `vis-providers-native/tests/oauth.rs`, loopback callback or device
  exchange for that provider. It does not sign in to a real account.

### Shared features

| Feature | State and boundary |
| --- | --- |
| Streaming | `T` Chat `choices[].delta` and tool fragments; Messages block, thinking signature and usage frames; Responses reasoning, output and terminal frames; native Gemini candidates and Cloud Code JSON. `T` headers, first bytes, first output, idle, semantic and total deadline paths; keepalive does not reset the semantic timeout. `Gap` exact event and error coverage. |
| Tool history | `T` plain Chat function calls, Messages `tool_use`/`tool_result`, Responses `function_call`/`function_call_output`, Gemini `functionCall`/`functionResponse`. `Live` provider-specific schema acceptance. |
| Media | `T` image codecs for Chat, Messages, Responses and Gemini; capability data is not proof of vendor access. `T` model-gated canonical audio (WAV/MP3 on Chat, selected Gemini audio) and PDF input. `T` native iteration attachments for complete inline PNG, JPEG, and WebP output. `T` browser restart and session isolation in `web/browser-turns.mjs`. No partial images or downloads. |
| Reasoning and cache | `T` common reasoning fields, Anthropic signed and redacted blocks and 1h beta, OpenAI cache key, Responses encrypted state and explicit breakpoints, Gemini thought signatures. `T` model and wire effort selection, Claude manual budgets and adaptive display, GLM toggle or effort, selected Gemini budgets, and rolling Anthropic cache placement. `T` Responses summary paragraph boundaries and native saved prefix continuity. `T` native prompt-cache keepalive. `Gap` complete provider-specific defaults. |
| Accounting | `T` offline settled tokens and costs from declared rates, OpenRouter catalog rates, the fallback estimate, and Codex fast and ultrafast multipliers. `Gap` complete cost and pricing-source coverage across all billed tiers and public replay sets. |
| Retries and limits | `T` loopback 429 and dropped connection, retry/refusal/error classifiers, OpenAI and Anthropic rate headers. `Live` vendor-specific response acceptance, refresh after credential rejection, and reset-credit side effects. `T` same-provider 429, network drop and overload retry before route fallback, and cooldown admission for `alternatives`. `Gap` exact retry telemetry and provider-error presentation. |
| Other IDs and auth | Native Gemini is a configurable API style, not a picker entry. `zai-coding` is an alias, not a separate Vis preset. Explicit compatible endpoints use a custom provider. The fleet does not use cloud request signatures; Bedrock and Vertex signing are not supported. |

## Driver and native host

`vis-model::ModelDriver` supplies the engine provider port. It owns candidate
order, stream and retry deadlines, request repair, rate windows, probe state,
and cancellation. Codex uses a WebSocket when the host can supply the required
headers. The driver validates the encoded suffix before it reuses a cursor. A
failed upgrade uses SSE. A rejected cursor replays full input once. Ordinary
Anthropic Messages can create and continue a thread after proving the history
suffix, or replay once before output after a cursor miss. The thread rejects
new input while paused and does not continue a refused answer. A change to
the system or tools drops old signed thinking on replay. OAuth and explicit
server fallback use full Messages. With refusal fallback enabled, supported
Claude models request the server default fallback. The Messages codec keeps
the response text and records the model that served it. It discards thinking
and tool calls from the first model. The native gateway puts the refusal
category and the requested and serving models in the routing trace. It meters
usage at the serving model's declared rate. The native gateway keeps a bounded
Threads cursor in the home for five minutes. It stores the opaque message ID
and hashes of the request identity and history, not the credentials or text.
It removes the saved cursor before a continue request. `tools/e2e/prompt-cache.py
--threads` runs two real gateway processes with the same home. The loopback
provider receives only the next user message after the restart. Expiry, a
different identity or a changed history turns the cursor into a miss. The
gateway does not request WebSocket prewarm.

A watchdog retry records the reason, model, attempt, retry budget, delay and
phase message in `provider.retry`. A wait for response headers reports
`no-response`; a wait for bytes reports `stream-idle`; a wait for model
progress reports `stream-stalled`. The message distinguishes the first byte
from later bytes. It does not include provider bodies or transport exceptions.
The scripted clock test checks a header timeout and same-route retry. The
native journal test checks the retry payload against the gateway schema.

The native join applies `codex_fast_mode` and legacy `service_tier` only to
Codex. This keeps the speed setting off fallback routes. The fast mode charges
twice the normal rate. The ultrafast mode charges six times that rate. Apply
the multiplier to each priced token class, not to token counts.

The native join saves complete inline provider images with their iteration.
Clients read the descriptors from the artifacts route and read the bytes from
the iteration attachment route. Provider data is not a trusted file link. The
codec checks the base64 and the image signature, limits the number and size,
and does not download a URL or keep a partial image. The binary data does not
go in the replay message or the checkpoint. The browser stores the same raw
bytes with the iteration in one OPFS SQLite transaction. After a restart,
`tools/e2e/provider-image.py` (native) and `web/browser-turns.mjs` (browser)
check the bytes and reject reads from other sessions.

Native turn utilization includes the measured provider cache reads in a window
of eight requests on the same session and route. Samples are fresh for five
minutes from request start. The gateway saves the utilization snapshot with
its iteration, not the live meter. A cache-read sample alone does not assert
a future cache hit.

For supported Messages routes, the native join saves the last successful
request prefix in `session_state.prompt_cache_state` after the turn commits.
The next turn checks the account, request context, exact history prefix, and
expiry before it reuses cache marks. A changed context uses a fresh prefix.
The stored route, entry, and standing context use the stored row format. For
stock `anthropic` API-key requests with no tools or an ordered list of neutral
runtime tools, the gateway can also check a `pcctx-v1` digest and fixed-prefix
weight from stores written by earlier Vis versions. The same schema and
identity guards apply. The recorded cases cover four prefixes: no tools, one
tool, two tools, and the reverse of the two-tool list. If the route,
credential, workspace key, tool shape, standing context, or stable prefix
changes, use fresh history. Other source namespaces remain cold. The gateway
uses `pcctx-rust-v1` when it saves a new checkpoint.

`carries_the_pinned_writer_row_only_for_an_exact_request` reads a recorded
checkpoint frame with a synthetic completed turn. The test confirms reuse of
the saved prefix and rejects a different key, origin, workspace key, or tool
description. This is not a full HTTP turn recording or a live cache hit.

`tools/e2e/prompt-cache.py` uses a local Messages server and a staged runtime.
It completes a tool turn, checks the saved row, restarts the gateway, and
checks that the following request keeps the exact previous system and message
prefix, including cache marks. The SQLite test reads a recorded raw frame of
the storage codec and checks the decoded fields and expiry.

Before a model request, the driver compares a byte estimate with the routed
model's input limit. Below 85% of the limit, it does not load the tokenizer or
start a count request. At 85% or higher, it uses the first available count:

1. Exact count from `POST /v1/messages/count_tokens`, for direct Anthropic
   Messages routes only. It sends the prepared system, message, and tool inputs
   with the same authentication and beta headers, without generation options.
   The 10-second limit includes response headers and body.
2. Local `o200k_base` tokenizer estimate over the system instructions, messages,
   and tool declarations, with the same message framing as the byte estimate.
3. The byte estimate, if neither counter is available or succeeds.

A count above the limit stops before generation and gives the engine the input
count and limit for its emergency fold. A retry of the same request keeps the
result of the check.

Request health labels a successful remote count `anthropic-count-tokens` on the
`prepared-request` projection. This is a count of the full input, not a
per-part breakdown or the billed usage from generation.

`vis_providers_native::native_providers` takes plain provider data and an explicit
Vis home. It returns the driver, `Services.routing`, and `Services.providers`.
Translate `Config::providers()` into `ProviderConfig` at the native join. Pass
trusted `OAuthClient` entries at runtime; do not persist client secrets in the
config. Pass `HostHooks` to save config changes, persist session pins, publish
model changes, read workspace defaults, and use the owning SDK view vault.
Missing persistence hooks reject writes. Use the `ws` feature to enable the
native WebSocket port. Set the observer to connect retry and fallback notices to
the turn journal.

The native host atomically replaces owner-only OAuth files. On Unix its refresh
lock uses the same POSIX lock and path as Vis. A process-local guard also
serializes refresh tasks. A timeout does not exchange a rotating token without
the lock. These checks cover files and exclusion, not live token rotation.
The native host runs device polling in the background. The provider poll
route reads the retained verdict. For PKCE it listens on the registered IPv4
loopback port, or accepts the pasted redirect URL if that port is in use.
The host uses a Tokio `LocalSet`. Native OAuth tests use loopback token and
metadata endpoints. `NativeOptions::app_callbacks` enables a registered app
URI only for an explicitly selected client. Completion requires the full URI
and matching state. The default binary does not opt stock clients into that
mode. The operator can set `VIS_ANTHROPIC_APP_CLIENT_ID` or
`VIS_ANTIGRAVITY_APP_CLIENT_ID` to a client registered for the app URI.
Use the matching `_CLIENT_SECRET` variable if the registration has a secret.
This setting replaces the stock client for that provider.
`HostHooks::project_provider` selects a trusted installed adapter by session
and provider ID. Each returned flow ID stays tied to that adapter. Its default
implementation can use `HostHooks::project_bindings` to lease the approved
registrations in that session. The default host connects both hooks to the
reviewed extension workers. The binding serves status, model names, limits,
sign-in and logout. Only the scoped driver and the host sign-in flow can call
the private credential callback.
`GET /v1/router?context_session_id=…` uses the scoped fleet from
`HostHooks::project_fleet`. A scoped row replaces a machine row with the same
ID. Unknown sessions use the machine fleet. A flow ID stays on the worker that
started it, even if a follow-up names a different session. After reload, an old
flow cannot access the new worker. An uncredentialed managed provider starts
sign-in only when a model request selects it. An explicit sign-in for the same
registration joins that attempt. The host checks a new credential before use.
The worker can print instructions during the authorized callback. Polling shows
up to 16 lines from that callback, including on completion. `AuthPrint` is the
host port for this output. It does not expose credentials or other callbacks.
`tools/e2e/project-provider.py` checks this with an approved neutral runtime
package and a local model endpoint. Full catalog and quota shaping remain open.
Vendor entitlement and complete vendor account discovery require a live account.

`bin/golden provider` scripts Chat, Messages, Responses, Gemini and Cloud Code
on loopback. The native tests run a text and tool turn for each style, then
verify fallback on a 429 and a connection drop. They do not start a gateway.
The `provider-auth-refusals` golden set compares unknown-provider and missing-flow
replies with the recording. It does not start a real authorization flow.
`tools/e2e/live-providers.py --presets` uses the default release binary
and all 15 loopback providers. It configures and lists the route, completes
key sign-in where needed, runs text and jailed tool turns, and checks session
usage, turn cost, and iteration cost. OpenRouter gives a catalog price for
the fixture model. The other presets use the fallback estimate because
the fixture model has no declared price. Use `--text-only` without a staged
guest and `--preset ID` for one registration. OAuth presets use synthetic
endpoint keys here; the separate OAuth tests cover callback and token exchange.

On gateway `120755ff`, all 15 preset probes passed both turns with a staged
worker and the macOS jail. None lacks loopback tool proof. This does not
prove guest HITL in the locked session package or vendor tool acceptance.

The same text and tool probes passed with the locked runtime package on
`97de8027` with the staged package launcher. Neither proof calls a vendor.

For tool turns, give the absolute paths to the staged runtime packages
and jail resources with `--packages` and `--resources`. `bin/golden stage`
prints the runtime stage directory, then the package directory. The jail
resources are in `resources/` under the runtime stage directory.

The stream decoder is read only when its last chunk made it terminal. The
driver asks `StreamCodec::ended`, which reads one flag, so the work for a
chunk does not depend on the text received before it. The full
`FinalResponse` is built once, after the terminal event. The earlier shape
copied the complete response after every chunk: a 4.2 MB chat reply in
2048 byte transport chunks took 518 ms before and 9.6 ms after, release
build on macOS arm64 (`--release`, best of five turns). A tool schema keeps the
property names the caller chose. `strict` and `additionalProperties` are
removed only where a schema keyword can stand, also inside `properties`,
`patternProperties`, `$defs`, `definitions` and `dependentSchemas`.

## Live proof (needs the user)

`bin/provider-live --run` runs one short text turn and one tool turn for
each configured preset. It checks the selected provider, completed reply,
tool trace, token usage, and cost report. It reports a named skip for
missing setup and returns a nonzero exit code when a probe fails. `--preset ID`
selects one provider. `--run` is required to send a request.
On `120755ff`, a deliberately empty environment produced 15 named skips and
exit 0. A successful exit alone is not a live acceptance result.

On 2026-12-06, live text turns passed on `anthropic-coding-plan`
(`claude-sonnet-5-5`), `openai-codex` (`gpt-6.2-sol`) and `alibaba-token-plan`
(`qwen3.8-max`). Claude and Qwen sent a `py3` call. The tool turns did not
pass, because the staged guest from `bin/golden stage` did not start
("Cannot start the confined session worker"); the loopback preset probe fails
in the same way. In three turns of one session, Claude read 1,886 of 1,912
input tokens from the cache, Codex 43,008 of 43,294 and Qwen 58,368 of
58,753. `alibaba-token-plan` reports a cost of 0 for `qwen3.8-max`.

Later on 2026-12-06, the jailed tool turns passed on the same three presets
with a release `vis-micro` from the cache warmer branch (`1a0b2fff`, on
`acf6629b`): `anthropic-coding-plan` (`claude-haiku-5-5`), `openai-codex`
(`gpt-6.2-astra`) and `alibaba-token-plan` (`qwen3.8-max`). Each row reported
"Text, tool, usage and cost": the model called `py3` once in the jail and gave
the printed result. Use the golden runtime resources that contain `vis-jail`
and the staged `runtimes` directory as `--resources` and `--packages`.

A live warm on `anthropic-coding-plan` (`claude-opus-5-5`) used a probe build
that changes only the cache TTL of that preset from one hour to five minutes.
A runtime worker gives a tool at most about 300 seconds, so a one-hour warm
cannot occur in one tool call. The first request wrote 34,978 tokens to the
cache. The warm went out 270.0 seconds after that reply, during a 285-second
`py3` call. It read 34,975 of 34,979 input tokens from the cache, made 1 output
token and cost USD 0.007031. The trajectory showed it as one `is_cache_warm`
step, and the turn cost included it.

Use a disposable test account. The commands can incur charges. A provider can
rotate an OAuth refresh token. The script runs with a temporary home and does
not import credentials from the user’s home. Supply test credentials through
private environment setup, not command arguments or shell history. For each
preset, convert the ID to uppercase and replace `-` with `_` to get its
`VIS_ACCEPT_<ID>` prefix. Set `<prefix>_MODEL` to a tool-capable model.

Run `bin/provider-live --plan` to print the plan without
reading credentials, starting a gateway, or making a request. Add
`--preset ID` to print one row. Cost classes are not quotes. A text turn or
a tool turn can retry or make more than one model request.

| Preset | Model variable | Credential variable | Optional variable | Calls | Cost class |
| --- | --- | --- | --- | --- | --- |
| openai | `VIS_ACCEPT_OPENAI_MODEL` | `VIS_ACCEPT_OPENAI_KEY` | None | Catalog lookup; one text turn; one tool turn with a follow-up | Token metered; model rate applies |
| anthropic | `VIS_ACCEPT_ANTHROPIC_MODEL` | `VIS_ACCEPT_ANTHROPIC_KEY` | None | Catalog lookup; one text turn; one tool turn with a follow-up | Token metered; model rate applies |
| anthropic-coding-plan | `VIS_ACCEPT_ANTHROPIC_CODING_PLAN_MODEL` | `VIS_ACCEPT_ANTHROPIC_CODING_PLAN_AUTH_JSON` | None | Catalog lookup; one text turn; one tool turn with a follow-up; token exchange or refresh if needed | Plan quota; possible overage |
| openai-codex | `VIS_ACCEPT_OPENAI_CODEX_MODEL` | `VIS_ACCEPT_OPENAI_CODEX_AUTH_JSON` | None | Catalog lookup; one text turn; one tool turn with a follow-up; token exchange or refresh if needed | Plan quota; possible overage |
| github-copilot | `VIS_ACCEPT_GITHUB_COPILOT_MODEL` | `VIS_ACCEPT_GITHUB_COPILOT_KEY` | None | Catalog lookup; one text turn; one tool turn with a follow-up; token exchange or refresh if needed | Plan quota; possible overage |
| zai | `VIS_ACCEPT_ZAI_MODEL` | `VIS_ACCEPT_ZAI_KEY` | None | Catalog lookup; one text turn; one tool turn with a follow-up | Token metered; model rate applies |
| zai-coding-plan | `VIS_ACCEPT_ZAI_CODING_PLAN_MODEL` | `VIS_ACCEPT_ZAI_CODING_PLAN_KEY` | None | Catalog lookup; one text turn; one tool turn with a follow-up | Plan quota; possible overage |
| alibaba-coding-plan | `VIS_ACCEPT_ALIBABA_CODING_PLAN_MODEL` | `VIS_ACCEPT_ALIBABA_CODING_PLAN_KEY` | None | Catalog lookup; one text turn; one tool turn with a follow-up | Plan quota; possible overage |
| alibaba-token-plan | `VIS_ACCEPT_ALIBABA_TOKEN_PLAN_MODEL` | `VIS_ACCEPT_ALIBABA_TOKEN_PLAN_KEY` | None | Catalog lookup; one text turn; one tool turn with a follow-up | Token metered; model rate applies |
| openrouter | `VIS_ACCEPT_OPENROUTER_MODEL` | `VIS_ACCEPT_OPENROUTER_KEY` | None | Catalog lookup; one text turn; one tool turn with a follow-up | Token metered; model rate applies |
| ollama | `VIS_ACCEPT_OLLAMA_MODEL` | None | None | Catalog lookup; one text turn; one tool turn with a follow-up | Local compute |
| lmstudio | `VIS_ACCEPT_LMSTUDIO_MODEL` | None | None | Catalog lookup; one text turn; one tool turn with a follow-up | Local compute |
| antigravity | `VIS_ACCEPT_ANTIGRAVITY_MODEL` | `VIS_ACCEPT_ANTIGRAVITY_AUTH_JSON` | `VIS_ACCEPT_ANTIGRAVITY_CLIENT_SECRET` | Catalog lookup; one text turn; one tool turn with a follow-up; token exchange or refresh if needed | Plan quota; possible overage |
| mistral | `VIS_ACCEPT_MISTRAL_MODEL` | `VIS_ACCEPT_MISTRAL_KEY` | None | Catalog lookup; one text turn; one tool turn with a follow-up | Token metered; model rate applies |
| opencode-go | `VIS_ACCEPT_OPENCODE_GO_MODEL` | `VIS_ACCEPT_OPENCODE_GO_KEY` | None | Catalog lookup; one text turn; one tool turn with a follow-up | Plan quota; possible overage |

No live account or local model server was contacted. Give the absolute paths
for the staged runtime packages and jail resources:

```sh
bin/provider-live --run --packages "$packages" --resources "$resources"
```

## Manual live checks

Use a separate gateway home and explicit test accounts. Do not read or
change the user's running gateway. Do not log keys, token bodies, device
codes, PKCE verifiers, or account headers.

Start a disposable daemon first. Do not inherit credentials for accounts that
you do not want to test. Status, model and limits reads can contact a live
provider before you send a turn. Set `packages` and `resources` to the
absolute paths from the explicit acceptance instructions.

```sh
probe=$(mktemp -d)
mkdir "$probe/home" "$probe/vis"
binary="$PWD/target/release/vis-micro"
export HOME="$probe/home" VIS_HOME="$probe/vis"
export VIS_GATEWAY_RESOURCES="$resources" VIS_NO_AUTO_INSTALL=1
mkdir "$VIS_HOME/runtimes"
cp -R "$packages/." "$VIS_HOME/runtimes/"
printf 'Probe home: %s\n' "$VIS_HOME"
"$binary" gateway start --host 127.0.0.1 --port 0 --require-token
```

In another shell use the loopback address that the daemon printed, and read
its token privately from `$probe/vis/gateway.token`. Set `VIS_PROBE_URL` and
`VIS_PROBE_HOME` to those locations. The example uses curl config on standard
input so the token does not appear in the argument list. To set a key use the
TUI's provider settings on this daemon rather than a key on the command line.
Replace `openai` with the ID from the table:

```sh
id=openai
probe_api() {
  method=$1 route=$2
  shift 2
  printf 'header = "Authorization: Bearer %s"\n' "$(cat "$VIS_PROBE_HOME/gateway.token")" |
    curl --config - --silent --show-error --fail-with-body -X "$method" \
      -H 'x-vis-protocol: 23' -H 'accept: application/json' "$@" "$VIS_PROBE_URL/$route"
}
probe_provider() {
  id=$1
  probe_api GET "v1/providers/$id/status" &&
  probe_api GET "v1/providers/$id/models?show_all=true" &&
  probe_api GET "v1/providers/$id/limits"
}
```

Run only the command for the account or local server under test. Set its key
or use its registered sign-in in the TUI first, as applicable.

| Preset | Live status, models and limits command |
| --- | --- |
| OpenAI | `probe_provider openai` |
| Anthropic | `probe_provider anthropic` |
| Anthropic Coding Plan | `probe_provider anthropic-coding-plan` |
| OpenAI Codex | `probe_provider openai-codex` |
| GitHub Copilot | `probe_provider github-copilot` |
| Z.ai | `probe_provider zai` |
| Z.ai Coding Plan | `probe_provider zai-coding-plan` |
| Alibaba Coding Plan | `probe_provider alibaba-coding-plan` |
| Alibaba Token Plan | `probe_provider alibaba-token-plan` |
| OpenRouter | `probe_provider openrouter` |
| Ollama | `probe_provider ollama` |
| LM Studio | `probe_provider lmstudio` |
| Antigravity | `probe_provider antigravity` |
| Mistral | `probe_provider mistral` |
| OpenCode Go | `probe_provider opencode-go` |

After sign-in, select a model that the account can use. The next commands
can call the live model and incur a charge. Use a disposable workspace and
pass a listed model name as `model`. Repeat the last GET until the turn ends.
Check the trace for the provider and model that answered.

```sh
probe_api PATCH v1/router --json "$(jq -nc --arg p "$id" --arg m "$model" \
  '{provider:$p,model:$m}')"
mkdir -p "$VIS_PROBE_HOME/probe-workspace"
sid=$(probe_api POST v1/sessions --json "$(jq -nc \
  --arg w "$VIS_PROBE_HOME/probe-workspace" '{channel:"tui",root:$w,runtime_id:"python"}')" | jq -er .id)
tid=$(probe_api POST "v1/sessions/$sid/turns" \
  --json '{"request":"Reply with one word: ready."}' | jq -er .turn_id)
probe_api GET "v1/sessions/$sid/turns/$tid"
probe_api GET "v1/sessions/$sid/turns/$tid/trace"
```

1. With each key preset, verify positive and rejected auth, list models,
   and stream a short request. Verify a tool round trip on a capable model,
   and a limits result where the table names a service. Check the local
   presets with a real model server and with the server stopped.
2. For each OAuth preset, test sign-in, cancel, expiry, refresh, logout,
   and account isolation. Test a simultaneous refresh
   before using a shared account in production. For Copilot, test the seat
   endpoints and the separate GitHub credential and inference lease.
3. For Codex, check SSE and WS with a tool follow-up, rejection of an old
   cursor, and fallback after a failed upgrade. Verify that turn-state and
   quota updates do not cross accounts. Do not redeem a reset credit
   without approval to spend it.
4. For Antigravity, check project discovery and onboarding, model filtering,
   tool signatures, usage, and missing user info. For browser deployment,
   verify the transport and credential boundary for each supported origin.
