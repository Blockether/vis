# Native turn join

The native loop takes HTTP turns, runs the engine in one local task, saves turns and iterations on the SQLite worker and publishes through the Hub journal. The default binary builds the provider fleet from machine settings. Turn, Queue and State routes are registered. `routed` means the route is registered.

## Installed runtime checks

A session pins a runtime version and full package SHA-256. First admission, worker launch, review and pin check every byte. Every admission and retained-worker attach checks the review marker. A changed package returns `409 runtime-package-unavailable`. Vis never substitutes another package for the session.

| Digest cache | Requirement |
| --- | --- |
| Root | Canonical on local APFS, ext4, XFS or Btrfs. All entries regular files or directories on the root device. |
| Key | Path, size, mode, inode, device, nanosecond change and modification times, manifest digest and reviewed package digest. |
| Fill and miss | Change times at least one second before scan. Cache only after identical scans before and after the full digest. A changed scan, new process or unsupported filesystem forces a full check. |

Text turns leave worker startup and idle age alone. Tool calls can attach a live worker after pin and authority checks. State migration has its own worker path. The idle worker cap still applies. `VIS_ENV_IDLE_TTL_MS` defaults to 30 minutes and disables age eviction at zero or below. `VIS_ENV_REAPER_INTERVAL_MS` defaults to 60 seconds.

## Checks

| Test | Coverage |
| --- | --- |
| `tools/e2e/live-providers.py` | Fresh `HOME`, `VIS_HOME`, DB and loopback port. All five provider styles passed text and jailed `py3` on macOS ARM64. Pinned worker 0.5.40 runs `print(6 * 7)` and replies `The result is 42.`. Checks saved trace cost and duration. Released SDK 0.9.2 passed text, tool, stream, queue, cancel and fork. `--restart` and `--graceful` check stopping during a provider call and recovering the turn and queue from checkpoints. |
| `tools/e2e/hitl.py` | A confined `py3` block calls `hitl.ask` with the package SDK and dependencies. TUI 0.9.2 submits through the shared View route, and the block receives a typed answer. The operator test submits the Companion action payload over HTTP. Checks clean drain after answer, forced drain and SIGKILL with the form open. On restart the old form is gone. The unfinished iteration opens a new form and answering it completes the same turn once. |
| `tools/e2e/council.py` | Jailed leader runs `council.run` for two children, awaits both and prints answers. The watch settles with no open requests. Both editions passed on macOS ARM64 with a scripted provider. Mixed Council and shell Task waits and pending question replies remain untested. |
| `tools/e2e/mcp.py` | Saves a server in machine state and invokes it from a jailed block. The jailed stdio server returns a computed value without access to gateway state. Configured HTTP servers use the native HTTP port. |
| `tools/e2e/client-extensions.py` | Only the manifest owner can see and answer the bound guest call. This and the MCP check passed on macOS ARM64 with both editions. Package installer and worker, MCP OAuth, remote task and input callbacks and Python per-server handles still need bindings. |
| `tools/e2e/files.py` | Preview, bounded session root suggestions, trusted editor and signed media range request. File references and tickets check the current session root and session read policy on every request. Symlinks and gateway state are refused. File picker, SDK writes, extension file hooks and guest attachment creation still need bindings. Set `VIS_FILE_EDITOR` to a trusted absolute path. |

`tools/e2e/tui-managed.py` runs the Vis 0.8.14 and 0.9.2 launchers and TUIs in a PTY. Each gets a fresh `HOME`, `VIS_HOME` and loopback port. It checks public routes and uses screen text to time answer keystrokes.

- With no address, the launcher pairs as `vis-agent-native`, starts and reuses the daemon, runs text and jailed `py3`, queues a prompt and cancels. On TUI restart the same session runs another turn and appears in the session list.
- A named SDK lease opens an Input View. With the daemon and lease active, it survives TUI restart. The session row and list show waiting until the answer reaches the owner receipt.
- After SIGKILL, a new launch replaces the stale registry and has no pending form from the old owner. Managed stop removes the registry and closes the port.

Pass `--launcher` and `--tui` from the same macOS release, `--binary` for `vis-micro`, `--runtimes` for installed packages and `--resources` for the pinned jail library and digest. Run the loopback test outside a sandbox so the gateway can jail the worker. [Release setup](RELEASE.md)

`POST /v1/admin/drain` holds new turns and parks active ones. `timeout_ms` and `grace_ms` default to 60,000 and 10,000 ms for clean and forced phases. The response counts `parked`, `forced` and `running`. The replacement resumes eligible turns by ID after the last saved iteration and restores the held queue. Python memory and Input View receipts are process-local. Pending turns honor the recovery age limit.

## Host API

| Interface | Role |
| --- | --- |
| `vis_core::turns::Turns` | `call`, `sdk_state`, `running_count`, `drain` to park active work and `restore` to load host checkpoints before readiness. |
| `ViewRegistry::ask_input` | Opens a session-owned guest Input View and waits for answer or cancel. A weak gateway reference lets the store close during a wait. The host binds `session.ask_form` on the admitted session connection and keeps its receipt off guest threads and other sessions. |
| `NativeTurns::with_factories` | Takes store, native events, clock and one `Factories`. Its `Execution` provides engine `Provider`, `Tools`, canonical request, route, source parameter and display language. |

The default binary uses `vis-model` and `vis-tools` with `native`. The first `py3` call starts the selected installed package with the confined process adapter. The worker can call Council, MCP and callbacks from the session manifest owner. Windows workers, credential handles, MCP OAuth and live Activity still need host bindings.

SQLite restores queue rows, holds and admission receipts. Event startup scans abandoned producers before readiness. Prompt assembly, session root and attachment admission, queued upload durability, folds, warm-cache and goal writes, child handoff and fleet state remain partial. Owner wait lacks a wait loop and client-call observation.
