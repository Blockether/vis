# Native turn join

The native loop takes HTTP turns, runs the engine in one local task, saves turns and iterations on the SQLite worker and publishes through the Hub journal. The default binary builds the provider fleet from machine settings. Turn, Queue and State routes are registered. `routed` means the route is registered.

## Installed runtime checks

A session stores the runtime ID. The gateway uses the selected package for that ID, including after an update. A worker checks the installed package before it runs. The checkpoint records the data format and a checksum of the saved data.

| Digest cache | Requirement |
| --- | --- |
| Root | Canonical on local APFS, ext4, XFS or Btrfs. All entries regular files or directories on the root device. |
| Key | Path, size, mode, inode, device, nanosecond change and modification times, manifest digest and reviewed package digest. |
| Fill and miss | Change times at least one second before scan. Cache only after identical scans before and after the full digest. A changed scan, new process or unsupported filesystem forces a full check. |

Text turns leave worker startup and idle age alone. Tool calls can attach a live worker after package and authority checks. State migration has its own worker path. A session with a client keeps its worker. After the last client leaves, `VIS_ENV_IDLE_TTL_MS` (default 60 seconds) ends it. Zero or below disables this. `VIS_ENV_REAPER_INTERVAL_MS` defaults to 1 second.

`POST /v1/admin/drain` holds new turns and parks active ones. `timeout_ms` and `grace_ms` default to 60,000 and 10,000 ms for clean and forced phases. The response counts `parked`, `forced` and `running`. The replacement resumes eligible turns by ID after the last saved iteration and restores the held queue. Python memory and Input View receipts are process-local. Pending turns honor the recovery age limit.

## Host API

| Interface | Role |
| --- | --- |
| `vis_gateway_core::turns::Turns` | `call`, `sdk_state`, `running_count`, `drain` to park active work and `restore` to load host checkpoints before readiness. |
| `ViewRegistry::ask_input` | Opens a session-owned guest Input View and waits for answer or cancel. A weak gateway reference lets the store close during a wait. The host binds `session.ask_form` on the admitted session connection and keeps its receipt off guest threads and other sessions. |
| `NativeTurns::with_factories` | Takes store, native events, clock and one `Factories`. Its `Execution` provides engine `Provider`, `Tools`, canonical request, route, source parameter and display language. |

The default binary uses `vis-llm` and `vis-tools` with `native`. The first `py3` call starts the selected installed package with the confined process adapter. The worker can call Council, MCP and callbacks from the session manifest owner. Windows workers, credential handles, MCP OAuth and live Activity still need host bindings.

SQLite restores queue rows, holds and admission receipts. Event startup scans abandoned producers before readiness. Prompt assembly, session root and attachment admission, queued upload durability, folds, warm-cache and goal writes, child handoff and fleet state remain partial. Owner wait lacks a wait loop and client-call observation.
