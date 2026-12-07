# Native turn join

The native loop takes HTTP turn requests, runs the engine in one local task,
and writes turns and iterations on the SQLite worker. It publishes engine
events through the native Hub and its journal. The default binary builds the
provider fleet from machine configuration. Turn, Queue and State routes are
registered. A route marked `routed` is not a full behavior claim.

## Installed runtime checks

The session pins a runtime version and the SHA-256 of its full package. The
first admission for a package checks all bytes. A new worker launch, a review
or a pin also checks all bytes. The gateway checks the installed review marker
on every admission and when it attaches a retained worker. It refuses a changed
package with `409 runtime-package-unavailable`. It does not choose another
package for that session.

An in-memory cache can skip the full digest on local APFS, ext4, XFS and
Btrfs. The root must be canonical. Every entry must be a regular file or
directory on the root device. The cache key includes each path, size, mode,
inode, device, and the change and modification times with nanoseconds. It
also includes the manifest digest and the reviewed package digest. All change
times must precede the scan by at least one second. A full digest can enter the
cache only if the scans before and after the check are equal. A different
scan, a new process or an unsupported filesystem uses the full digest.

A text turn does not start a session worker in normal operation. A tool call
can attach the session's live worker after the pin and authority checks.
Except for the existing idle-worker cap, the idle age and sweep interval
default to 30 minutes and 60 seconds. The host can set
`VIS_ENV_IDLE_TTL_MS` and `VIS_ENV_REAPER_INTERVAL_MS`. A non-positive TTL
turns off age eviction. A text turn does not reset the idle age. This does
not change the separate worker path for a requested state migration.

## Checks

`tools/e2e/live-providers.py` starts the default binary with a new HOME,
VIS_HOME, database and loopback port. The five provider styles each passed a
text turn and a jailed `py3` turn on macOS ARM64. The tool ran `print(6 * 7)`
in the pinned 0.5.40 worker and the answer was `The result is 42.`. The test
checks the cost and duration in the saved trace. It makes no live model call.

The released SDK 0.9.2 passed text, a tool call, event streaming, queue, cancel
and fork. `tools/e2e/tui-managed.py` runs the released launchers and TUI
binaries from Vis 0.8.14 and 0.9.2 in a PTY, each with a fresh HOME, VIS_HOME
and loopback port. The launcher pairs the TUI with the engine as
`vis-agent-native`. With no explicit address, each release starts and reuses
the daemon, runs a text turn and a jailed `py3` turn, queues a message,
and cancels the running turn. After the TUI restarts, another message runs
in the same session and the public session list includes that session. A
named SDK lease opens an Input View. Both TUIs show it after a TUI restart
while the daemon and lease stay active. The session row and list show that
it is waiting. The TUI answer reaches the owner receipt and clears the
waiting state. After SIGKILL, another launch replaces the stale registry.
The new daemon has no pending form from the dead owner. Managed stop removes
the registry and closes the port. The pass conditions use public routes. The
terminal text only tells the test when to send the answer keystrokes.

Pass `--launcher` and `--tui` from the same macOS release, `--binary` for
`vis-micro`, `--runtimes` for the installed package store, and
`--resources` for the pinned jail library and digest (see [release setup](RELEASE.md)).
The test uses only its loopback provider. Do not start it inside another OS
sandbox: the gateway starts the worker in its own jail.

`tools/e2e/hitl.py` uses the pinned Python SDK in a confined worker and the
TUI 0.9.2. The model calls `hitl.ask` in a `py3` block. The gateway
opens an Input View for that session, and the turn waits for the answer.
The TUI submits the answer through the same View route as other clients.
The live block receives the typed SDK answer and the original turn completes.
The operator test also submits the same form by HTTP with the Companion
action payload, without sending a TUI keystroke.
The runtime package supplies the SDK and its dependencies. The gateway binds
`session.ask_form` on the admitted session connection. It does not expose a
form receipt to a guest thread or to another session.

`POST /v1/admin/drain` holds new turns and parks active turns. Its optional
`timeout_ms` and `grace_ms` fields bound the clean and forced phases. They
default to 60,000 and 10,000 ms. The response gives `parked`, `forced` and
`running` counts. A replacement native gateway continues an eligible turn
with the same turn ID and reloads the held queue. It starts after the last
saved iteration. It does not repeat a settled iteration or restore Python
memory. Pending turns use the configured recovery age limit.

`tools/e2e/hitl.py` checks a clean drain after the answer, a forced drain
while the form is open, and SIGKILL while the form is open. An Input View is
not a turn checkpoint: its receipt belongs to the old process. On forced
restart the old form is gone; the unfinished iteration runs again and opens
a new form. The TUI answers that form and the same turn completes once.
`tools/e2e/live-providers.py --restart` and `--graceful` also check recovery
of a turn stopped during a provider call and continuation of its queue.
These checks use the native checkpoints.

The View owner replays match all 12 Input View and all 14 live View
recorded golden exchanges. A wrong owner and a missing View get the same 404
and the same public message. Both sets are required.

The populated replays below use the default binary with the worker and
jail staged. The local Chat provider uses a fixture key. They do not change
the recordings or schemas. The `bin/golden compat`
command does not stage these inputs; its table is in [COMPAT.md](COMPAT.md).

`tools/e2e/council.py` uses the same pinned jailed worker with a scripted
provider. A leader block starts two children with `council.run`, awaits both
records, and prints their answers. A Council watch settles with no open
requests after the children finish. This passed with `vis-micro` and `vis` on
macOS ARM64. It does not test mixed Council and shell Task waits or pending
question replies.

`tools/e2e/mcp.py` saves an MCP server in machine state and invokes it from a
jailed block. Its stdio server runs in the native jail, returns a computed
value and cannot read gateway state. The same host uses the native HTTP port
for configured HTTP servers. `tools/e2e/client-extensions.py` checks that the
client that owns a callback manifest can answer a bound guest call, and that
a different client cannot see or answer it. Both tests passed with `vis-micro`
and `vis` on macOS ARM64. The package installer and worker
are not bound. MCP OAuth, remote task and input callbacks, and the Python
per-server handles are not bound.

`tools/e2e/files.py` checks preview, suggestions, opening a file in a trusted
editor, and a signed media range request. Native file references use the same
session read grant. The gateway checks the current workspace and read policy
on each request, including requests with a ticket. It refuses symbolic links
and gateway state. The file picker and SDK write routes are not bound here.
Suggestions use a bounded workspace scan. Extension
file access hooks and guest attachment creation are not bound. Set the trusted
absolute `VIS_FILE_EDITOR` path to enable the editor action.

The three populated replays use the default binary and a local Chat provider.
They do not change the recordings or schemas.

| Golden set | Match | Diff | Unimplemented |
| --- | ---: | ---: | ---: |
| `turns` | 15 | 8 | 0 |
| `read-populated-turns` | 17 | 15 | 0 |
| `read-populated-events` | 12 | 6 | 0 |
| `read-populated-sessions` | 22 | 12 | 0 |

The recorded turn reads include zero `cache_read_cost` where the gateway
omits it. The recorded SSE tool card includes `display_code`, and its ready
frame has a current turn in one queue/cancel exchange where the gateway
returns null. The
golden tool exchange returns `Golden reply.` instead of `The result is 42.`;
the separate PTY test checks the actual tool output. Transcript block IDs
and Markdown differ. A client registration after a turn reports one client
where the recording reports two. Session detail omits `running_council`, and the
session list replay differs in its setup exchanges and the settings
revision. The runtime list does not show the staged Python worker. The
session slash list lacks `/cd`, and suggestions return `files-unavailable`
where the recording lists `golden.txt`. Search and alert text reflect the different
tool answer. Other differences include session access, prompt, and the cost
in trace, inspect, trajectory and usage. These results do not cover all turn traffic.

## Host API

`vis_core::turns::Turns` is the portable turn port. In addition to
`call` and `sdk_state`, `running_count` reports active work, `drain` parks it,
and `restore` lets the host reload its own checkpoints before readiness.
`ViewRegistry::ask_input` opens a session-owned guest Input View and waits for
its response or cancellation. The callback holds a weak gateway reference
so an input wait cannot hold the store open on shutdown.
`NativeTurns::with_factories` takes the store, native events, clock and one
`Factories` object. Its `Execution` supplies an engine `Provider`, `Tools`,
canonical request, route, source parameter and display language. The default
binary joins `vis_model` and `vis_tools_native` here. The first legacy `py3`
call starts a confined worker. The host discovers installed packages but
cannot run a selected package until it has the neutral process adapter.
The worker can call Council, MCP and callbacks from the client that owns the
session manifest. Windows workers, credential handles, MCP OAuth clients
and live Activity still need host bindings.

Queue rows, hold state and admission receipts reload from SQLite. Native event
startup also scans abandoned producers before readiness. Production prompt
assembly, workspace and attachment admission, queued upload durability,
folds, warm-cache and goal writes, child handoff and fleet state are not fully
joined. Owner wait has no wait loop or client-call observation.
