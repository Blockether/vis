# Routes and command line

Gateway routes use host ports for runtime, file, event, site and snapshot operations.

## Host connections

| Port | Behavior |
| --- | --- |
| `SessionHost::runtimes`, `SessionHost::run_block` | Need an active runtime. Defaults list nothing and run no code. A session root change calls `release_session` to discard the worker. |
| `FileHost::files` | `Content`, `Preview`, `Open` and `Suggest` use the session read grant. A media link authorizes one GET target within that policy. |
| `events::Sources` | Supplies topic streams and can replace the SDK event source. Built-in SDK topic streams use one named lease and skip extension callbacks and the internal bus. |
| `SiteHost` | Supplies installed docs, brand data and proxy status. Native starts without a proxy listener. `/metrics` reports real lease and event counts. Some host counters and the auth breaker retain initial values. |
| `Snapshots` | Export, import and trajectory use the [session store](subsystems/store.md). |

## Council routes

Owner: `crates/gateway/vis-gateway-core/src/routes/agents.rs`. Use cases: [Council API](../resources/vis-docs/council-api.md#http-routes).

| Route | Body or query | Result |
|---|---|---|
| `GET /v1/sessions/:sid/council` | `group_id` | `default_group_id`, and `activation_id` of the running turn or null. |
| `GET /v1/sessions/:sid/council/members` | `group_id` | Active sessions: `session_id`, `title`, `state`. |
| `GET /v1/sessions/:sid/council/threads` | `after`, `limit`, `group_id` | Thread roots without content. |
| `GET /v1/sessions/:sid/council/entries` | `after`, `limit`, `thread_id`, `group_id` | A page of entries. `after` is the last entry ID. `limit` is 1 to 50. |
| `GET /v1/sessions/:sid/council/entries/:entry-id` | `group_id` | One entry with its replies. |
| `POST /v1/sessions/:sid/council/entries` | `content`, `activation_id`, `title`, `thread_id`, `reply_to`, `ping`, `reply_required`, `idempotency_key`, `files`, `group_id` | Publishes as `:sid`. `activation_id` must be the running turn of `:sid`, else `409 inactive-session`. |
| `POST /v1/sessions/:sid/council/wake` | `content`, `title`, `thread_id`, `idempotency_key`, `group_id` | Pings `:sid` itself. Works after its turn ends. |
| `POST /v1/sessions/:sid/council/changed` | `after` | A `CouncilWatch` task for requests from children of `:sid`. |

The gateway admits one person. Every client with the gateway token may act as any session,
as it may already start turns in it. An entry sent over HTTP has `source: "sdk"`. Only blocks that
run in a session publish with `source: "host"` and a checked `source_ref`. Recipients see the source.

## Known differences

- Upload staging limits bytes, count and time. It skips transcoding and exposes only some attachment types during queued or running turns. The model skips stored page notes. Suggestions skip ignore filters, Git status and recent-use scores.
- VISSNAP v3 moves one session's stored rows. It leaves out Council, child sessions, Activity, managed session trees and external attachment bytes. Import skips exported settings and remaps only some embedded attachment IDs. ATIF is export-only with partial step and tool detail. Some transcript selectors and credential redactions are missing.
- `vis` serves manual HTML from `VIS_DOCS_DIR` or `vis-docs` next to the executable. Missing files get a path-specific 404. Print streams plain deltas without reconnecting. Some advanced modes and formats differ. Provider calls use the gateway port. [Companion, HTTP attach and print](CLI.md#native-host-limits)

Install the SDK from this checkout (`vis-agent==0.10.0`) with `uv pip install "$(tools/sdk-source)"`.
Run `tests/sdk_smoke.py` and `tests/cli_rest_smoke.py` with a `turn-fixture` build. Both take a binary path and use a temporary home and free loopback ports. Only the CLI check sends model requests, through a scripted local provider.
