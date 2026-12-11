# Model providers

The gateway owns model routes, credentials, quotas, retries and events. `vis-providers` encodes model requests and decodes replies. It uses no sockets, files, processes or clock. Model APIs have their own wire formats.

## Decision

Use `vis-providers` with host ports. Treat Codex source as protocol evidence and keep the Codex workspace out of dependencies.

`vis_model::native` uses HTTP/1.1 on rustls with ring. Hyper is test-only. It streams bytes without automatic redirects or decompression. It retries a bodyless `GET` once if a reused socket closes before the response. `src/native/h2.rs` provides HTTP/2 for APNs only.

The gateway enables `vis-model/native-websocket`, so `openai-codex` tries a WebSocket first and other providers use HTTP/SSE. `vis-model/websocket` takes a custom `ModelDriver::with_websocket` port. See [release sizes](../deps/vis-model.md).

Codex HTTP sends the cache key in `session-id` and `prompt_cache_key`. A caller header wins. ChatGPT keys on `session-id`. The repeated 43,000-token prefix got 43,008 cache reads with the header and zero without it. A requested stream uses SSE unless the response declares JSON, even without `Content-Type`.

## Prompt cache keepalive

On an active turn, the host warms explicit-breakpoint routes that report cache reads or writes. It resends the prompt and tools to the same route with one output token. It skips Responses, server threads and budget thinking, with no retry or fallback.

| Timing | Rule |
| --- | --- |
| Due | 90% of TTL and at least 10 seconds before expiry. |
| Stop | Late timer, expected savings below USD 0.05, endpoint or account change, real request, new turn, cancel or session release. |
| Window | 60 minutes from the last real reply, only while the turn runs. No setting. |

The next saved iteration records the warm. It adds cost to the turn alone, leaves model iteration tokens unchanged, emits no turn events, and appears as an ATIF `is_cache_warm` step.

## Provider inventory

The picker has 15 entries. `T` means tested offline, `Live` needs an account, seat or local server, `Gap` means missing or partial, and `—` means inapplicable.

Request tests compare method, URL, normalized headers and full JSON. They check and remove `accept-encoding: identity` before fixture comparison. Unless specified, trim the final base slash, append the wire path and discover with `GET /models`. A configured nondefault base overrides the lease base. Explicit model style overrides provider style.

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

| Source | Rules |
| --- | --- |
| Enterprise Server | Set a trusted hostname in gateway env `VIS_COPILOT_ENTERPRISE_DOMAIN`. Sign in again. Device code, token poll, lease and saved credentials stay in that realm. Public sign-in, env tokens and Keychain entries cannot be reused. Reject foreign lease hosts and fall back to `copilot-api.<domain>`. Quota is unsupported. Public GitHub never receives the enterprise token. |
| Enterprise Cloud | Public sign-in plus the business seat endpoint. |
| macOS Keychain | Set `VIS_COPILOT_KEYCHAIN` to the absolute path of a readable Keychain. Look up service `copilot-cli`, account `github.com` after saved sign-in and env tokens are unavailable. Cache hits and misses for 60 seconds. Vis leaves the item untouched and never stores its token. Logout clears Vis sign-in. Remove the external source to stop fallback. |

Tests use a fake Keychain and loopback Enterprise Server.

### Recorded provider wire fixtures

`tests/providers/` holds captured requests and shared response vectors. Requests compare URL, codec headers and key-sorted JSON bytes. Tests mask secrets, check the SSE transport header separately and share the generated request UUID in Cloud Code. Cases cover string and block system messages and JSON object and schema output on Chat and Responses. Vector counts refer to shared dialect or classifier cases. All run offline without accounts or servers.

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

| Offline check | What it covers |
| --- | --- |
| Z.ai GLM | Seven effort cases per row. Enabled thinking sets `clear_thinking: false`. Disabled thinking omits it. History replay is outside this check. |
| Cloud Code images | Cloud Code omits image parts. Public Gemini can send `inlineData`. Live Cloud Code support is unverified. |
| Cancellation | All 18 preset and dialect pairs keep the transport open until cancel. Cancel drops a request before headers and closes the body after headers. |
| Chat and Messages | Chat text and tool deltas. Messages visible text, thinking progress and settled usage. Last usage wins, so output-only reports zero input tokens. |
| Thinking count | Without a count, subtract the byte estimate of visible output (bytes/4) from total. |
| Gemini and Responses | Complete signed Gemini replay without a synthetic tool result. Responses text, reasoning, usage and fixed-rate cost. |
| Limits | Two Google quota errors compare class, retryability and delay. Ten shared header cases compare request, token and unified windows. Eight retry plans compare budget, hints and policy. Date-form `Retry-After` uses the normal ladder. The default fleet sets no RPM or TPM gates. |
| Routing | `llm.routing/provider-fallback` after 429 budget exhaustion or a transient 5xx swap. `llm.routing/model-fallback` after excluding an unsupported model. Compare 429 (`Retry-After: 1`), 503, 529 and 400 (`model_not_supported`) in `tests/providers/routing.json` and `llm_routing_trace` on a settled iteration. `provider.retry` tracks retries separately. |
| OAuth | `tests/providers/reauthentication.json` checks refresh and error projection with an in-memory store and a refused expired or revoked grant. After a first visible delta, native loopback expires the credential and keeps the partial turn. Refused refresh blocks the next model request, reports `rejected` and emits typed `iteration.error`. New PKCE sign-in replaces the account for the next stream. Logout clears saved Vis credentials without remote revocation. |

### Offline evidence by preset

Tests prove the listed dialect behavior offline. `Open` marks missing proof and `N/A` marks an unsupported preset feature.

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

| Key | Test |
| --- | --- |
| P | `tools/e2e/live-providers.py --presets` checks fixture usage and cost on loopback. OAuth uses synthetic endpoint credentials. |
| S | `vis-model/tests/model.rs::text_and_tool_turns_over_all_five_styles` |
| A | `vis-providers/tests/provider_wire.rs::messages_keeps_the_hidden_thought_signature` |
| R | `vis-providers/tests/codecs.rs::responses_separate_summary_parts_and_fill_missing_deltas_once` |
| E | GLM cases in `vis-providers/src/reasoning.rs::reasoning_wire_cases` |
| H | `vis-providers/tests/codecs.rs::chat_preserves_content_and_emits_verbatim_fragments` |
| Q | `vis-providers/tests/gemini.rs::multimodal_request_and_signed_tool_replay` |
| I | `vis-providers/tests/codecs.rs::replay_and_image_wires_use_the_same_canonical_turn` |
| O | `vis-providers/tests/codecs.rs::provider_images_accept_only_complete_inline_raster_output` |
| M | `vis-providers/tests/media.rs::binary_parts_use_each_providers_wire_shape` |
| C | `vis-providers/tests/codecs.rs::cache_marks_the_shared_system_and_three_transcript_tails` |
| F | `vis-providers/tests/codecs.rs::codex_speed_changes_wire_and_price_for_only_that_preset` |
| G | `vis-providers/tests/fleet.rs::copilot_uses_wire_specific_paths_and_transcript_headers` |
| K | `vis-providers/tests/fleet.rs::alibaba_token_plan_checks_key_without_claiming_quota` |
| L | `vis-providers/tests/fleet.rs::quota_pool_lowest_and_codex_spark_are_not_guesses` |
| OG | `vis-providers/tests/fleet.rs::quota_rows_without_display_value_are_dropped` |
| OR | `vis-model/src/native/routes/openrouter.rs::catalog_refresh_is_public_and_auth_checks_the_key` |
| AU | `vis-model/tests/oauth.rs` runs callback or device exchange on loopback. |

### Shared features

| Feature | State and boundary |
| --- | --- |
| Streaming | `T` Chat `choices[].delta` and tool fragments; Messages block, thinking signature and usage frames; Responses reasoning, output and terminal frames; native Gemini candidates and Cloud Code JSON. `T` headers, first bytes, first output, idle, semantic and total deadline paths; keepalive does not reset the semantic timeout. `Gap` exact event and error coverage. |
| Tool history | `T` plain Chat function calls, Messages `tool_use`/`tool_result`, Responses `function_call`/`function_call_output`, Gemini `functionCall`/`functionResponse`. `Live` provider-specific schema acceptance. |
| Media | `T` image codecs for Chat, Messages, Responses and Gemini; capability data is not proof of vendor access. `T` model-gated canonical audio (WAV/MP3 on Chat, selected Gemini audio) and PDF input. `T` native iteration attachments for complete inline PNG, JPEG, and WebP output. No partial images or downloads. |
| Reasoning and cache | `T` common reasoning fields, Anthropic signed and redacted blocks and 1h beta, OpenAI cache key, Responses encrypted state and explicit breakpoints, Gemini thought signatures. `T` model and wire effort selection, Claude manual budgets and adaptive display, GLM toggle or effort, selected Gemini budgets, and rolling Anthropic cache placement. `T` Responses summary paragraph boundaries and native saved prefix continuity. `T` native prompt-cache keepalive. `Gap` complete provider-specific defaults. |
| Accounting | `T` offline settled tokens and costs from declared rates, OpenRouter catalog rates, the fallback estimate, and Codex fast and ultrafast multipliers. `Gap` complete cost and pricing-source coverage across all billed tiers and public replay sets. |
| Retries and limits | `T` loopback 429 and dropped connection, retry/refusal/error classifiers, OpenAI and Anthropic rate headers. `Live` vendor-specific response acceptance, refresh after credential rejection, and reset-credit side effects. `T` same-provider 429, network drop and overload retry before route fallback, and cooldown admission for `alternatives`. `Gap` exact retry telemetry and provider-error presentation. |
| Other IDs and auth | Native Gemini is a configurable API style, not a picker entry. `zai-coding` is an alias, not a separate Vis preset. Explicit compatible endpoints use a custom provider. The fleet does not use cloud request signatures; Bedrock and Vertex signing are not supported. |

## Driver and native host

`vis-model::ModelDriver` supplies the engine provider port. It owns candidate order, stream and retry deadlines, request repair, rate windows, probes and cancellation.

| Feature | Behavior |
| --- | --- |
| Codex continuation | When the host can supply headers, try WebSocket without prewarm. Reuse the cursor only after checking the encoded suffix. A refused upgrade (426 and other 4xx) and a request too large for the socket (the `x-codex-websocket-max-message-bytes` limit, or close code 1009) use SSE at once. 429, 5xx, lost connections and dropped streams get 5 retries with backoff (0.25 s doubling, or `Retry-After`); then the session stays on SSE, after the last `Retry-After`. A rejected cursor replays full input once. |
| Anthropic Threads | Check the history suffix before continuing. On a cursor miss, replay once before output. A paused thread rejects input. A refused answer cannot continue. System or tool changes drop old signed thinking on replay. OAuth and explicit server fallback use full Messages. |
| Threads storage | Keep a bounded cursor in Vis home for five minutes with opaque message ID and request identity and history hashes. Omit text and credentials. Remove before continuing. Expiry or identity or history changes cause a miss. `tools/e2e/prompt-cache.py --threads` starts two gateways with one home. The loopback server gets only the next user message after restart. |
| Claude refusal fallback | When enabled on supported models, request the server default fallback. Keep response text and serving model and discard the first model's thinking and tools. Trace refusal category and requested and serving model. Price at the serving model's declared rate. |
| Watchdog | `provider.retry` gives reason, model, attempt, budget, delay and phase. `no-response` waits for headers, `stream-idle` for bytes and `stream-stalled` for model progress. The message distinguishes the first byte from later bytes and omits provider bodies and transport exceptions. A scripted clock checks header timeout and same-route retry. The native journal checks the schema. |
| Codex pricing | `codex_fast_mode` and legacy `service_tier` apply only to Codex routes. Fast prices each priced token class at 2× and ultrafast at 6×. Token counts stay fixed. |
| Image attachments | Validate base64, signature, count and size. Complete inline images save with the iteration. Read descriptors from artifacts and bytes from iteration attachments. Skip URLs and partial images. Replay and checkpoints omit bytes. `tools/e2e/provider-image.py` tests bytes and cross-session refusal after restart. |
| Utilization | Cache reads use the last eight requests on the same session and route, for five minutes from request start. Save utilization with the iteration. The live meter stays in memory. Cache reads measure past use only. |
| Saved prefix | Supported Messages routes write the successful prefix to `session_state.prompt_cache_state` after commit, including route, entry and standing context. Reuse requires the same account, route, credential, workspace key, tool shape, standing context and exact stable prefix before expiry. Other namespaces start cold. Save `pcctx-rust-v1`. Stock `anthropic` API-key requests can read `pcctx-v1` and its fixed-prefix weight with zero or ordered neutral runtime tools and the same schema and identity checks. Cases cover zero, one, two and two reversed tools. |
| Prefix tests | `carries_the_pinned_writer_row_only_for_an_exact_request` uses a saved frame and synthetic turn, rejecting changed key, origin, workspace key or tool description. `tools/e2e/prompt-cache.py` checks the saved row and exact system and message prefix with marks on the next request after a staged tool turn and restart. SQLite decodes fields and expiry from a raw frame. |
| Decode and schemas | `StreamCodec::ended` reads one flag per chunk. Build `FinalResponse` once at terminal. A 4.2 MB Chat reply in 2048-byte chunks took 9.6 ms on macOS arm64 (`--release`, best of five). Keep caller property names. Remove `strict` and `additionalProperties` only at keyword positions, including nested schemas under `properties`, `patternProperties`, `$defs`, `definitions` and `dependentSchemas`. |

The estimate is bytes/4 times a factor that each provider and model learn from usage (`request_health::Calibration`). Before the first reply, assume 2.5 bytes per token. Each reply's input tokens, and each exact count, move the factor 30% toward the sample. Requests under 256 units or with images give no sample. The project drivers share the factors. The native host saves each change to `~/.vis/token-calibration.json` (atomic rename) and loads it at start; a missing or invalid file starts from the prior.

Below 85% of the routed input limit, use the calibrated estimate alone. At or above 85%, take the first count that succeeds:

1. Direct Anthropic Messages only: `POST /v1/messages/count_tokens` with prepared system, messages and tools, matching auth and beta headers and no generation options. The 10-second limit covers headers and body. Request health labels this full-input count `anthropic-count-tokens` on `prepared-request`.
2. The calibrated estimate.

Above the input limit, return the count and limit for emergency folding before generation. Same-request retries reuse the check.

| Host interface | Setup |
| --- | --- |
| `vis_model::native::native_providers` | Pass plain provider data and explicit Vis home. Adapt `Config::providers()` to `ProviderConfig`. Get the driver, `Services.routing` and `Services.providers`. Pass trusted `OAuthClient` entries at runtime and keep secrets out of config. The `ws` feature enables the native port. The observer writes retries and fallbacks to the turn journal. |
| `HostHooks` | Save config changes and session pins, publish model changes, read project defaults and use the owning SDK view vault. Missing persistence hooks refuse writes. |
| Native OAuth | Atomically replace owner-only files. Unix uses the Vis POSIX lock and path plus a process-local refresh guard. Timeout leaves rotating tokens alone. Run background device polling on Tokio `LocalSet`. The poll route reads the verdict. PKCE listens on the registered IPv4 loopback port or accepts a pasted redirect when it is busy. Tests use loopback token and metadata endpoints and do not test live rotation. |
| `NativeOptions::app_callbacks` | Enables an app URI for the selected client. Completion requires full URI and matching state. Stock clients default to loopback. `VIS_ANTHROPIC_APP_CLIENT_ID` or `VIS_ANTIGRAVITY_APP_CLIENT_ID` replaces the stock client with a registered app client. Set the matching `_CLIENT_SECRET` if required. |
| `HostHooks::project_provider` | Select a trusted installed adapter by session and provider ID. Default uses `HostHooks::project_bindings` to lease approved registrations from reviewed extension workers. Bindings serve status, models, limits, sign-in and logout. Only the scoped driver and host sign-in can call the private credential hook. |
| `HostHooks::project_fleet` | `GET /v1/router?context_session_id=…` overlays scoped rows by ID. Unknown sessions use the machine fleet. Flow IDs stay with their original worker, even with a different session on follow-up. Reload invalidates old flows. |
| Managed sign-in | A model request selecting an uncredentialed provider starts sign-in. Explicit sign-in for that registration joins it. The host checks new credentials. `AuthPrint` exposes up to 16 authorized callback lines through poll, including completion, and omits credentials and other callbacks. |
| Project provider test | `tools/e2e/project-provider.py` uses an approved neutral runtime and local endpoint. Full catalog and quota shaping are open. Entitlement and complete account discovery need a live account. |

`bin/test-env provider` scripts five styles on loopback. Native tests run text and tools plus 429 and dropped-connection fallback without a gateway. `tools/e2e/live-providers.py --presets` runs all 15 on the default release binary, lists and configures routes, signs in with keys where needed and checks usage and turn and iteration costs. Only OpenRouter has a fixture catalog rate. Others use estimates. OAuth uses synthetic keys. All presets passed text and jailed tool turns on macOS with staged packages. HITL and vendor acceptance need separate checks.

Use `--text-only` without a guest or `--preset ID` for one preset. For tools, pass absolute `--packages` and `--resources`. `bin/test-env stage` prints the stage path then package path. Jail files are in the stage's `resources/`.

## Live proof (needs the user)

`bin/provider-live --plan` prints setup without reading credentials or starting a gateway. Use `--preset ID` for one row. `--run` sends a short text turn and a tool turn. It checks provider, reply, trace, usage and cost. Missing setup produces named skips (15 and exit 0 with an empty environment). Probe failure exits nonzero.

Use a disposable account and private environment setup. Requests can cost money, retry or rotate refresh tokens. The script starts with a temporary home and imports no user credentials. Convert the ID to uppercase with underscores for `VIS_ACCEPT_<ID>`. Choose a tool-capable `<prefix>_MODEL`.

| Live test on 2026-12-06 | Result |
| --- | --- |
| Text and cache | `anthropic-coding-plan` (`claude-sonnet-5-5`), `openai-codex` (`gpt-6.2-sol`) and `alibaba-token-plan` (`qwen3.8-max`) passed. Cache reads over three turns in one session were 1,886/1,912, 43,008/43,294 and 58,368/58,753 tokens. Qwen reported cost 0. Claude and Qwen sent `py3`, but staging failed with “Cannot start the confined session worker”, also on loopback. |
| Jailed tools | Release `vis-micro` `1a0b2fff` on `acf6629b` passed text, one `py3` call with printed result, usage and cost on `claude-haiku-5-5`, `gpt-6.2-astra` and `qwen3.8-max`. Point `--resources` to the stage containing `vis-jail` and `--packages` to staged `runtimes`. |
| Cache warm | `claude-opus-5-5` with a test TTL of five minutes instead of one hour. Tool calls get about 300 seconds, too short for the one-hour TTL. The first request wrote 34,978 tokens. The warm went out 270.0 seconds after the reply, during a 285-second `py3` call. It read 34,975 of 34,979 input tokens, made one output token and cost USD 0.007031. ATIF recorded one `is_cache_warm` step and the turn included its cost. |

Cost classes describe billing and quota.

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

Pass absolute package and jail resource directories:

```sh
bin/provider-live --run --packages "$packages" --resources "$resources"
```

## Manual live checks

Use a disposable home and explicit test accounts. Leave the running user gateway alone. Keep keys, token bodies, device codes, PKCE verifiers and account headers out of logs. Clear credentials for accounts outside the test. Status, models and limits can contact providers. Set `packages` and `resources` to absolute staged paths.

```sh
probe=$(mktemp -d)
mkdir "$probe/home" "$probe/vis"
binary="$PWD/target/release/vis"
export HOME="$probe/home" VIS_HOME="$probe/vis"
export VIS_GATEWAY_RESOURCES="$resources" VIS_NO_AUTO_INSTALL=1
mkdir "$VIS_HOME/runtimes"
cp -R "$packages/." "$VIS_HOME/runtimes/"
printf 'Probe home: %s\n' "$VIS_HOME"
"$binary" gateway start --host 127.0.0.1 --port 0 --require-token
```

In another shell, set `VIS_PROBE_URL` to the printed loopback address and `VIS_PROBE_HOME` to `$probe/vis`. Keep `$probe/vis/gateway.token` private. The example passes it to curl over stdin. Set keys in the test TUI and choose a preset ID. [Attach protocol](../ATTACH.md)

```sh
id=openai
probe_api() {
  method=$1 route=$2
  shift 2
  printf 'header = "Authorization: Bearer %s"\n' "$(cat "$VIS_PROBE_HOME/gateway.token")" |
    curl --config - --silent --show-error --fail-with-body -X "$method" \
      -H 'x-vis-protocol: 25' -H 'accept: application/json' "$@" "$VIS_PROBE_URL/$route"
}
probe_provider() {
  id=$1
  probe_api GET "v1/providers/$id/status" &&
  probe_api GET v1/models | jq --arg id "$id" '.models | map(select(.provider == $id))' &&
  probe_api GET "v1/providers/$id/limits"
}
```

Sign in or set the key for the account or local server under test. Run its row:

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

Set `model` to a listed model this account can use. The turn can incur charges. Use a disposable project folder. Poll the turn GET until it ends, then check provider and model in the trace.

```sh
probe_api PATCH v1/router --json "$(jq -nc --arg p "$id" --arg m "$model" \
  '{provider:$p,model:$m}')"
mkdir -p "$VIS_PROBE_HOME/probe-project"
sid=$(probe_api POST v1/sessions --json "$(jq -nc \
  --arg w "$VIS_PROBE_HOME/probe-project" '{channel:"tui",root:$w,runtime_id:"python"}')" | jq -er .id)
tid=$(probe_api POST "v1/sessions/$sid/turns" \
  --json '{"request":"Reply with one word: ready."}' | jq -er .turn_id)
probe_api GET "v1/sessions/$sid/turns/$tid"
probe_api GET "v1/sessions/$sid/turns/$tid?include=trace"
```

| Preset | Live checks |
| --- | --- |
| Key | Accepted and rejected auth, models, short stream, tool round trip on a capable model and any listed limits service. Run local presets with the model server up and stopped. |
| OAuth | Sign-in, cancel, expiry, refresh, logout and account isolation. Check concurrent refresh before sharing an account. For Copilot, check seat endpoints and the separate GitHub credential and inference lease. |
| Codex | SSE and WS with tool follow-up, stale cursor rejection, fallback after failed upgrade and account isolation for turn state and quota. Get approval before spending reset credit. |
| Antigravity | Project discovery and onboarding, model filtering, tool signatures, usage and missing user info. |
