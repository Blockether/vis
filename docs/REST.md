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

## Known differences

- Upload staging limits bytes, count and time. It skips transcoding and exposes only some attachment types during queued or running turns. The model skips stored page notes. Suggestions skip ignore filters, Git status and recent-use scores.
- VISSNAP v3 moves one session's stored rows. It leaves out Council, child sessions, Activity, managed session trees and external attachment bytes. Import skips exported settings and remaps only some embedded attachment IDs. ATIF is export-only with partial step and tool detail. Some transcript selectors and credential redactions are missing.
- `vis` serves manual HTML from `VIS_DOCS_DIR` or `vis-docs` next to the executable. Missing files get a path-specific 404. Print streams plain deltas without reconnecting. Some advanced modes and formats differ. Provider calls use the gateway port. [Companion, HTTP attach and print](CLI.md#native-host-limits)

Install the SDK from this checkout (`vis-agent==0.10.0`) with `uv pip install "$(bin/sdk-source)"`.
Run `tests/sdk_smoke.py` and `tests/cli_rest_smoke.py` with a `turn-fixture` build. Both take a binary path and use a temporary home and free loopback ports. Only the CLI check sends model requests, through a scripted local provider.
