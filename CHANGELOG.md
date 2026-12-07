# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/),
and this project adheres to [Semantic Versioning](https://semver.org/).

## [Unreleased]

## [v0.10.5] - 2026-12-07

### Added

- Contract: a runtime package can give commands for native Windows on Arm (`windows-arm64`).

### Changed

- Release: the macOS release checks run on the local Mac. Hosted macOS runners did not start in time.
- Release: the live cold Maven install test runs on main pushes, not in the release check. It failed the v0.10.4 release check once, so v0.10.4 was not published.

## [v0.10.4] - 2026-12-07

### Fixed

- Companion: the folder picker does not show branch names.
- Release: GitHub did not give a hosted macOS runner to one v0.10.3 release check, so v0.10.3 was not published. v0.10.4 has the same changes.

## [v0.10.3] - 2026-12-07

### Fixed

- Release: the native SDK test step reads the host load with options that BSD ps also accepts. The v0.10.2 release failed on this step on macOS and was not published.

## [v0.10.2] - 2026-12-07

### Changed

- TUI: Vis ships the new native terminal client. It opens sessions through the attach stream and recovers a session after a lost frame, a reconnect or a cancelled queue row.
- Store: Vis keeps turn statistics by delta and indexes running turn attempts, so a long session does not make each turn slower.

### Fixed

- Council: Vis closes a child request when the reply is stored, so a waiting child gets the answer and a later read shows no open request.
- Contract: session create declares its launch options.
- Extensions: a session starts the workers of its project extensions at the same time. With seven extensions the first session opens in about 2.5 s, not 12 s.
- SDK: threads that share a local stdio engine take turns in order. A thread that waits for an input answer no longer keeps the pipe from a second thread.

## [v0.10.1] - 2026-12-07

### Added

- Sessions: the gateway attaches a session with one bounded snapshot. The TUI and Companion open sessions through this attach stream, and they recover a session that lost a frame or an attach.
- Runtime: when a block times out, Vis collects hang evidence (runtime stacks and worker logs) before it stops the worker.

### Fixed

- Runtime: Linux jailed package workers start again. The worker pid lookup below the jail launcher failed with a null pointer error.
- Runtime: the hang report names the pid of the worker, not of the jail launcher or Bubblewrap.
- Runtime: Vis tells the model when the runtime repaired a block, keeps block output up to the worker limit and reads worker frames in chunks.
- Runtime: package workers keep their callable contracts, block accounting and display.
- Extensions: loose extensions get tool and build metadata and show as loaded. Jailed children share the worker scratch. Release URLs compare without case, and extension releases pin their runtime manifests.
- Doctor: Vis reports the load result of each extension package.
- Updater: Vis accepts both terminal archive formats.

## [v0.10.0] - 2026-12-05

### Added

- Runtime: Vis runs sessions, extension tools and package commands in installed runtime packages. `runtimes.lock` pins the bundled runtime packages. Each package runs in a confined worker, and a session selects its runtime by id.
- Extensions: Vis discovers loose extension files without `vis-extension.json`. The person reviews the access of a loose extension, and its resource access stays in its directory. A manifest is necessary only for more grants.
- Docs: the manual reads the pages of the installed runtimes and shows them under **Runtime manuals**.
- Prompt audit: a page shows the assembled system prompt of each runtime and role.
- Windows: a bundled runtime package runs on Windows. Model commands run in PowerShell 7 in the Windows jail. vis-jail v0.2.0 gives host directory grants on Windows.
- Contract: host gateway stream frames, browser runtime launches and SDK access requests.

### Changed

- Sandbox: the gateway keeps up to 128 live sandboxes (`VIS_ENV_CACHE_MAX`). Before, the limit was 8, and a lead with many subagents lost each idle sandbox within one minute.
- Prompt: the system prompt has common rules and rules from the runtime package.
- Apps: Vis always shows apps. The three app switches are removed.
- Activity: the live ticker shows `waiting for N subagents` during a Council wait.
- Display: syntax colors stay in each client. The TUI keeps its own highlighters, and Companion keeps Prism.

### Removed

- Evals: evaluation support, the `evals` CLI and the gateway evaluation routes.

### Fixed

- Council: Vis stops each child when the leader turn fails or stops. The leader turn waits while a subagent runs.
- Activity: a cancelled step shows as stopped, not failed.
- Jail: Vis refuses writes to synthetic mount paths and keeps package workers alive on Linux.

### Removed

- Breaking: Vis no longer provides the evaluation API, SDK evaluation module, or Harbor suites. Session trajectory import and export remain available.

## [v0.9.2] - 2026-12-04

### Fixed

- Doctor: `vis doctor` reads the speech status only from a gateway that already runs. Before, it started a gateway in the background, which could load extensions and write files after `doctor` stopped.

## [v0.9.1] - 2026-12-04

### Fixed

- Gateway: a CLI command that starts while the gateway store opens waits for `/readyz` and sends the request again, with the same body. Before, it stopped with `The gateway store is starting.`
- Speech: local speech and transcription in the native binary no longer stop the process. The native image registers the ONNX node metadata constructor.

## [v0.9.0] - 2026-12-04

### Added

- Contract: `runtime.json` describes the protocol between a host and a guest runtime: the worker frames, the tool binding row and the reply envelopes.

### Changed

- Store: Vis starts a new SQLite store, `~/.vis/vis.mdb/store.db`. It does not open, change or migrate the old `vis.db`, so sessions from earlier versions do not show. A store from another schema is refused with an error. Each stored value is one JSON frame, compressed with zstd level 3. On real data a frame is about 29% of the JSON size, and a new store of the same work uses about 53% less disk.
- Gateway: state files, wire values, digests, cache keys and display text use JSON. Product code does not use EDN or the Clojure printer, and lint refuses `pr-str`, `prn-str`, `prn` and `pr` outside tests.
- Attachments: `attach` refuses a `kind` or `media_type` that is not a string, in `py3`, in a sandbox worker and in an extension. A wrong `audience` shows as JSON text.
- SDK: `Client.local()` and the test gateway wait for `/readyz`, so a call does not get `store-starting`. The SDK reads session snapshot format version 3.
- Prompt: the core prompt tells the agent to work in the project checkout, not in a copy or a temporary worktree. The rule that sent temporary files to `$TMPDIR` is removed.
- Runtime: the Babashka guest is a small RPC client. The host declares each guest tool, its tag, its help page and its contract in one table and sends them to the guest. The guest keeps the transport, file reads and writes, and `vis/gather`.
- Runtime: in Babashka, `vis/ls`, `vis/show`, `vis/edit`, `vis/attach` and the log tools give the same text, limits and errors as in Python. The `vis.ui` builders use the same defaults as in Python.
- SDK: Vis generates all Python and Babashka `vis.ui` builders from one table in the view schema. The Python builders keep their signatures and results. Python and Babashka run the same media and canvas arrow rules from the view schema.
- SDK: `logs().all()` on a Bash result reads the whole log window with one host call, in the sandbox, through the gateway and in Babashka.
- Python: the host renders the `ls` tree and the `attach` presentation. The printed text does not change.
- Python: `show` and `edit` use the same host code as Babashka. The printed text does not change. The host checks the arguments before the guest reads the path, so a bad `start` gives its error first, as before. `edit` keeps the special permission bits of the file. The host decides the path that the guest opens, so `show` reads and names a path such as `rows.txt/.` the same way in Python and Babashka. Errors of `show` and `edit` arguments come in the same order as before, also for values that fail to convert. A file larger than 16 MiB now gives an error. `edit` does not write when the file changes or is replaced during the call, and replaces the file atomically when the directory permits it. The next pages of `show` come from the first read of the file.
- Runtime: `show`, `ls`, `grep` and the log tools read pages through one host window in Python and Babashka. `all` on `grep` reads ten pages; `all` on the other tools reads to the end. `None` or `nil` reads to the end. A page count that is not a positive whole number gives the same error in both runtimes. Before, `all(0)` on a Python `grep` result printed the first page.
- Runtime: Python and Babashka build the help pages of the file, listing and attachment tools from one host declaration.
- Runtime: in Babashka, `all` reads the full window of a page with one host call, as in Python. When the folder does not permit a temporary file, or is mounted read-only, `edit` writes the file in place after the same check; a change between the check and the write is not detected.
- Activity: a Bash row in the TUI and in Companion shows a mark for the result of the command: passed, failed, running, or no verdict. The headline is the command without output plumbing. The directory shows only when it is not the workspace root. A failed command shows its first error line below the command. The row has no exit code, no line count and no row number. A command that still runs after its call returns shows `started`.

### Removed

- Store: Nippy, the store migrations, the migration of EDN state files and the import of version 1 session snapshots. A retry of a Council or agent request from before the upgrade can give a conflict.
- Prompt: the session scratch size warning. It changed the stable system prompt, so the provider cache of the next request could not be used.
- Activity: `fold_session` no longer adds a Folded steps row. The fold receipt stays in the output of the block.
- Board app: the `vis-board` package and its Companion prototypes are removed for now. `vis.ui.board` stays in the SDK. To remove an installed Board, delete `~/.vis/extensions/vis-board/current`, then `/reload`.

### Fixed

- Prompt cache: the next turn can reuse the last provider request after a stop or error. The request keeps the stored tool results and the notice that ends the turn.
- Prompt cache: a new turn continues the earlier provider request after an OAuth token refresh. Before, the turn start computed the cache identity with the token that the router had when Vis built it, so the turn sent the whole conversation without the cache. Vis also logs why a later turn has no request to continue: `absent`, `expired` or `invalid`.
- Prompt cache: a renewed OAuth token keeps the provider cache of the conversation for Claude, Codex, Copilot and Antigravity. The cache identity uses the account of the sign-in, not the token. Before, each token renewal started the next turn without the cache. Svar 0.7.254.
- Activity: each row of a command is in the Bash group in the TUI, in Companion and in the SDK. Before, a log read or an input in a later block made a row outside the group.
- Activity: a Bash row gets its mark when `wait(handle, timeout=seconds)` reads the end of the command. Before, the row stayed at `started`. A Bash row that an earlier version stored shows the mark in place of `exit N`. In the TUI, the command of a Bash row has the same ink and the same marks as in Companion.
- Context: after a fold or a transport fold, at the start of a turn that cannot use the earlier request, and when a parked turn continues, the model gets each changed `session` value again. Before, the model could keep an old value, such as the memory count or the iteration budget of a subagent, because the step that sent the change was removed from the request.
- Sandbox: a blocking `concurrent.futures.wait` on a Task, such as a Council child, now stops the time limit of the block. Before, Vis stopped the block at its time limit while the Task still ran.

## [v0.8.14] - 2026-12-02

### Fixed

- Team: the Companion and the TUI show a cancelled turn of the leader as cancelled.

## [v0.8.13] - 2026-12-02

### Added

- Babashka: when a Babashka worker does not answer or its control fails, Vis saves `hang.json` beside the worker log, as for a Python worker.

### Changed

- Jail: Vis polls an idle PTY less often.
- Team: the Companion and the TUI show the row of the leader only when it has a note. The timeline keeps the lane of the leader.

## [v0.8.12] - 2026-12-02

### Fixed

- Review: the review app runs Git again. Version 0.8.11 removed `Shell` from the SDK, and the review app still used it through `vis-lang-interface` 5.0.0.
- Extensions: Vis pins `vis-lang-interface` 5.2.0, `vis-lang-python` 2.0.2, `vis-lang-clojure` 2.0.2 and `vis-lang-javascript` 0.3.1. These versions start processes with `vis.Bash`. Before, a language extension failed with `module 'blockether.vis' has no attribute 'Shell'`.

### Changed

- Python: Vis writes the hang report of a Python worker as `hang.json` in wire JSON, not as `hang.edn`.

## [v0.8.11] - 2026-12-02

### Added

- Runtime: the Babashka guest gets the full sandbox surface.
- Extensions: when an old Python extension uses the removed `blockether.vis.extension` module, Vis shows the command that updates it. For an extension in the root of its repository, the command names the root folder.

### Fixed

- Runtime: a turn ends when Vis cannot enter its runtime. Before, the turn retried without end after the rename from `shell` to `bash`.
- Python: Vis does not write hang diagnostics for a discarded block, and it keeps the diagnostics when a cancellation races the unwind.
- Store: Vis removes expired cache rows and old shell log metadata.
- Council: the record of a failed child turn gives its error, with the code `turn_failed`.
- Native: the gateway heap limit is 8 GB, not 5 GB.

### Changed

- Gateway: the journal tailer does not copy idle heads on each poll. The session list reads less from the store. Extension callbacks use the same threads again.

## [v0.8.10] - 2026-12-02

### Added

- Gateway: clients receive the updates of turn attachments as events. A recording shows its transcription status until the transcription ends.
- Runtime: a client can select Babashka, and Vis runs its blocks over `/run`.
- Python: an error for a missing key or attribute shows the shape of the map.

### Fixed

- Live views: the engine counts only layout nodes for the limit of 64 nodes, as the SDK does. Menu items and the commands of a diff toolbar do not count. Before, the engine refused the Review app after each block when a diff had many files or checkpoints.
- Extensions: the `gh` extension works with an SDK that has `vis.Shell` and no `vis.Bash`.
- Gateway: a shutdown that hangs stops, and the start waits until the old daemon exits.
- Gateway: the gateway does not load speech TTS at start, and it releases the speech models when it stops.
- Gateway: a turn announcement does not hold attachment bytes.
- Attachments: an upload retries only when the gateway is unavailable. The Companion cancels the uploads of abandoned draft files and uses accepted uploads again after a send error.
- Bash: each run has a limit for the size of its disk log.
- Housekeeping: Vis keeps logs, scratch folders and sandbox turn snapshots in a size budget. It does not remove the files of a live session.
- Speech: ONNX Runtime telemetry is off for a custom Sherpa path.
- Clients: the session runtime is hidden, and the new-session mark shows again.
- Companion: a copy shows one confirmation.

### Changed

- Sandbox: `bash` replaces `shell`, and `run` is removed. `bash` returns a handle at once by default. Set `wait=` to wait up to a number of seconds. Bash handles are not awaitable. Use `wait(handle, timeout=seconds)` to wait again. The SDK exposes `Bash` instead of `Shell`. Vis renames the gateway routes and wire values, and migrates stored data.
- Progress: a Python block that uses no CPU now shows **Python is waiting** on the busy line of the TUI and the Companion. Before, the line showed **Python CPU 0%** for a block that sleeps, and the block looked stopped.
- Companion: a file uploads when you pick it in the composer. A recording reads its measures every 2 s.
- Attachments: Vis compacts a recording from its upload.

## [v0.8.9] - 2026-12-02

### Added

- Launcher: an update follows the recorded track.

### Fixed

- Attachments: small recordings stream with their waveform, and their measures show without a reload.
- Snapshots: Vis orders checkpoint commits and context disposal, and reads the turn list under the prune lock.
- Shell: the PTY bridge socket closes when its start fails.
- Council: a stopped leader stays idle after a restart.
- Queue: rows have no numbers, and quick moves stay steady.
- Launcher: an update accepts commits in uppercase, finds the beta of a commit from its tag, and shows correct texts.
- Companion: Android Vis does not freeze during a sign-in.

### Changed

- Turns: Vis keeps the replay of settled turns in a bounded cache. SQLite gives a turn a new revision when one of its steps changes. In long sessions, the turn start reads the history up to 6 times faster.
- Turns: the turn start reads the provider history without Activity rows and request health.
- Store: each iteration keeps its tool, failure and fold counts. A usage read does not decode the steps. The new columns have no CHECK, so the first start after the update does not scan the iteration table.
- Companion: one shared clock drives each running time, and the phase line renders once a second.

## [v0.8.8] - 2026-12-02

### Fixed

- Sandboxes: when a block reaches its time limit, the error tells that Vis discarded the changes of the block and restarted Python from the last saved state. Before, it told that the Python state was kept. Releases v0.8.6 and v0.8.7 have no native binaries because a native test failed on this text.

## [v0.8.7] - 2026-12-02

### Fixed

- Turns: when a provider stream breaks while the model writes only tool input, Vis sends the request again. Before, the turn stopped.
- Turns: when a stream stalls or the provider marks a response incomplete after output, Vis sends the request again. A response that a content filter stopped is not sent again.
- Turns: when you stop a turn while Vis waits to send the request again, the turn does not keep the discarded partial answer.

## [v0.8.6] - 2026-12-02

### Fixed

- Native: the native build loads the session runtime protocol again. Release v0.8.5 has no native binaries because of this defect.

## [v0.8.5] - 2026-12-02

### Added

- Runtime: Vis selects a session runtime in the engine. The gateway lists the runtimes of a session, and the SDK reads them with `Session.list_runtimes()`.
- Runtime: jailed Babashka sessions. The installer packages pinned Babashka runtimes and stages verified runtime packages.
- Installer: a native update keeps a rollback selection.
- Views: `ui.tally` and `ui.compare` components, and code marks.
- Background: rows have labels, the list has chips, and one action stops all rows.
- Council: guidance has a gossip rule and decision rules.
- Companion: the share sheet offers Vis for files, and the model picker uses the settings rows.
- Docs: the site publishes an OpenAPI 3.1 document of the gateway. It replaces the HTTP API page.

### Fixed

- Council: each subagent has a role. The default role is `implement`.
- Council: a cancelled task shows `CANCELLED`.
- Background: a Task tool row shows its text argument. The list does not show the Tasks of a subagent session, and rows stay in place while the list is open.
- Native: the native gateway has a heap limit of 5 GB.
- Sandboxes: when the machine has low memory, Vis stops idle sandboxes.
- Introspection: `read_session` finds a session by an ID prefix on each channel.
- Attachments: recordings can be up to 64 MiB.
- Runtime: Vis claims cached Python before it returns it, and closes the races that the TLA+ models found.
- Docs: the site build uses `ws` 8.23.1 (GHSA-37g9-w4hg-h9qr).
- Turns: when a provider stream breaks after answer text or tool input, Vis sends the request again. Before, the turn stopped.
- TUI: a running step shows a dot in a circle. Shared components in an Activity row stop two columns before the edge.

### Changed

- Activity: Council calls and extension shell calls have no row. The agent table, the team notes and the background list already show them. Your own `run()` and `shell()` commands keep their rows.
- Activity: a command row shows its end state at the edge: `exit 0`, `exit 1`, `stopped`, `timed out` or `failed`. Before, it showed only a failed exit.
- Prompt: when the task is done, the agent stops each shell that it started and does not need.

## [v0.8.4] - 2026-12-01

The v0.8.3 tag has no published release. Its native Linux test failed. Use v0.8.4. It includes all v0.8.3 changes.

### Added

- Decision models: optional INT8 bundles for `laya-typed-decisions`, `gliner2.5-small` and `decision2.0-kai-0.6b`. They are 2.9 to 4.2 times smaller, and the first request is up to 2.4 times faster. Install one with `vis-agent decisions models download --model NAME --precision int8`, then pass `precision="int8"` or set `VIS_DECISION_PRECISION=int8`. FP32 stays the default and the training format. A request for a missing INT8 bundle fails, and never uses FP32 instead. The decision models guide gives the measured accuracy.

## [v0.8.3] - 2026-12-01

The v0.8.2 tag has no published release. Its native Linux ARM64 SDK test failed. Use v0.8.3. It includes all v0.8.2 changes.

### Fixed

- Shell: a stopped shell reads `stopped` from its exit on. Before, a read before its final result showed `exited`.

### Changed

- Speech and decision models: a new Java package runs the ONNX models. GLiNER with 16 mixed questions is about 4.9 times faster.

## [v0.8.2] - 2026-12-01

### Fixed

- Council: a ping that was saved but not delivered before a stop or a crash now wakes its recipient when the gateway starts again. Before, the recipient never got it.
- Shell: a command that runs past its deadline stops before it can print more output. The launcher gets the stop signal before its child processes.
- Extensions: `vis-agent extension update` moves the version pin in `state.yml`, so the next sync keeps the new version.
- Python SDK: type checkers see the type of each low-level route method and each public attribute.
- Wire: an ambiguous wire key causes an error, and JSON numbers keep their exact value.
- Docs, Companion and relay: `cross-spawn` 7.1.2 removes a critical security advisory.

### Changed

- Gateway: `GET /v1/settings` reads the global skills and the toggle rows once for each request. A global settings read is about 5 times faster.
- Gateway: transcripts, usage and event replay use fewer database reads.
- Decision and speech models make fewer native calls. Parakeet uses four threads.
- Dependencies: svar 0.7.253 selects providers in one pass. fff 0.12.24 releases its overlay lock before a grep scan.
- CI: a minimum line coverage gate (engine 85%, Python SDK 88%), and each test JVM runs its tests one at a time.

## [v0.8.1] - 2026-11-30

The v0.8.0 tag has no published release. Its native binary failed the SDK file calls. Use v0.8.1.

### Fixed

- Gateway: the native binary runs the SDK file calls (`fs.read`, `fs.write` and others) of scripts. Before, these calls failed with `SDK request refused`, because the native build did not resolve some Java methods. The build now reports each unresolved method in every namespace.
- Sessions: a fork keeps the settings and the routing lock of its source session.
- Sign-in: the OAuth browser page shows the result of the sign-in.
- TUI: provider IDs show as you wrote them.

### Changed

- Sessions: `read_session` and the stored tool calls keep less Activity data, so large sessions load faster.

## [v0.8.0] - 2026-11-30

### Changed

- Python SDK (breaking change): one Python API serves extensions, scripts and programs. `from blockether import vis` gives `Client` and `AsyncClient` with the same operations and results. `Client.gateway()`, `Client.local()` and `Client.stdio()` replace `GatewayClient`, `HttpLocalEngineClient` and `StdioEngineClient`. `blockether.vis.aio` has the async form of each operation. The old `blockether.vis.engine` package and the `blockether.vis.extension` module are removed. An extension makes a `vis.Extension(...)` object.
- Python SDK (breaking change): new names. `notice` is `notify`, `bus` is `events`, `ctx` is `context` and `views` is `hitl` and `ui`. `context.workspace_root` replaces `ctx.workspace.root`. One `vis.Shell` class replaces the shell futures: `vis.Shell("command")` starts a command. Extensions log with `logging.getLogger`, not `vis.log`. `x-vis-sdk.legacy` in `sdk.json` maps each v0.7 name to its v0.8 name.
- Python SDK: `Session.read`, `Session.update`, and `Session.assign_group` return typed session handles. `Shell.logs(offset=...)` returns a log page. In async code, await the log reader on an async shell result. Use `InputRequest.cancel()` to close a form without values. Use `Attachment.filename` for the file name and the flat preset functions in `sounds`.
- Python SDK: `AsyncClient.stdio()` sends many requests at the same time on one pipe. When you cancel a request or close a stream, the engine continues to run and the client stays usable. `aio.context.run_in_thread` is awaitable and does not stop the event loop.
- Gateway: scripts can use `fs`, `state`, `secrets`, `notify`, `events`, `hitl.ask`, and `View.open` through new gateway routes. `secrets.write_file` writes to the caller's machine.
- Extensions: these versions require `vis-agent` 0.8.0: `vis-lang-interface` 5.0.0, `vis-lang-python` 2.0.0, `vis-lang-clojure` 2.0.0, `vis-lang-javascript` 0.3.0, `vis-spel` 0.2.0, `vis-decisions` 0.7.0, `vis-optmem` 0.8.0, `vis-graphify` 0.19.0, `vis-reel` 0.2.0 and `vis-podcaster` 0.4.0. An extension that uses the v0.7 API does not load. Update it, or keep Vis 0.7.3.

## [v0.7.3] - 2026-11-30

### Fixed

- Python extensions: the gateway loads an extension that keeps its code below `blockether`, for example `vis-decisions` with `blockether.vis_decisions`. Before, the gateway failed with `ModuleNotFoundError`, because it prepared the SDK before the paths of the extension were known. Only the command line could load such an extension.

## [v0.7.2] - 2026-11-30

### Fixed

- Python extensions: a package with C code now builds on a host that has gcc but no clang, for example Ubuntu. Before, `vis-graphify` failed to install on such a host, because the embedded Python asked for `clang`. When `clang` is not on `PATH` and `CC` is not set, Vis gives uv `CC=cc` and `CXX=c++`.

## [v0.7.1] - 2026-11-29

### Changed

- Python SDK: `vis-agent` installs Harbor 0.27.0 (before: 0.24.0) and does not pin LiteLLM. Harbor installs the LiteLLM version that it needs. The Vis agent of `blockether.vis.evals` accepts `reasoning_effort`, and a model name such as `anthropic/claude-fable-5-2` keeps a Vis provider ID that LiteLLM does not know. The first run after the update checks the Python packages of the SDK one time.
- Extensions: these versions require `vis-agent` 0.7.1: `vis-lang-interface` 4.3.4, `vis-lang-python` 1.20.3, `vis-lang-clojure` 1.20.32, `vis-lang-javascript` 0.2.10, `vis-spel` 0.1.40, `vis-decisions` 0.6.7, `vis-music` 0.2.3, `vis-optmem` 0.7.6, `vis-graphify` 0.18.5, `vis-reel` 0.1.8 and `vis-podcaster` 0.3.4. `vis-decisions` 0.6.7 uses Laya 0.5.7.

## [v0.7.0] - 2026-11-29

### Added

- Sandbox: `show(path, start, end)` returns the numbered lines of a file. Without `end`, it gives one page, and `next(page, None)` gives the next page. `edit(path, old, new)` changes a file only when `old` occurs one time. `edit(path, [(old, new), ...])` makes all the edits in one write. When a match fails, `edit` writes nothing and names the failed text.
- Sandbox: `run(cmd, cwd=None, timeout=None)` runs one command to its exit and returns the result. At the `timeout`, it stops the process and raises `TimeoutError`. `wait(handles, timeout=None)` waits for the first shell, app or subagent handle that finishes, and returns the `done` and the `pending` handles. It cancels nothing.
- Sessions API: `GET /v1/sessions/{sid}/inspect` reads one view of the record of a session: the turns, one turn with its final answer, the blocks, the usage, the diagnosis, the Council entries or the events. `search` finds the lines that hold the words. The Python SDK has it as `client.sessions.inspect(session_id, ...)`, and an extension as `vis.sessions.inspect(...)`. The call needs no `introspection` setting.

### Changed

- Python SDK (breaking change): one naming contract applies to `blockether.vis.extension` and `blockether.vis.engine`. `list`, `get`, `create`, `update` and `delete` operate on records, and `get` always reads a record. `handle` makes an object without a request. A namespace with one value has `get`, `set` and `clear`. Each parameter that names a session is `session_id`; `sid` and `target` are removed, also in `client.routes`.
- Python SDK (breaking change): on `client.speech`, `voices` is `voices.list`, `add_voice` is `voices.create`, `update_voice` is `voices.update`, `remove_voice` is `voices.delete` and `voice_sample` is `voices.sample`. On `client.sounds`, `save_preset` is `presets.save` and `delete_preset` is `presets.delete`.
- Python SDK (breaking change): `sessions.export` is removed; use `session.export()`. `session.delete()` returns `None`. `sessions.options(project)` needs the project. `ShellResult.stdout` and `ShellResult.stderr` are removed; read `result["out"]`. The type `ProviderJSON` is removed; use `JSONInput`.
- Python SDK: each parameter and each result of the public API has a type, and Ruff refuses a new function without one. `pyright --verifytypes blockether.vis` reports 99.9 % of the public symbols as known (6909 of 6913); before, it reported 85 %. The four that stay are the Harbor adapters of `blockether.vis.evals`, because Harbor has no type marker.
- Python SDK: `blockether.vis.extension` and `blockether.vis.activity` state their public names in `__all__`. A star import works outside a host, and the standard-library imports are not public. `JSONValue` is the type of a JSON result and `JSONInput` is the type of a JSON argument, so a builder accepts a `list[str]` variable.
- Python SDK: `CouncilPage` is one generic type for a page of entries and a page of threads. `vis.views.open(placement="attachment")` has the result type `LiveAttachment`. `Answer.get(name, fallback)` keeps the type of the fallback.
- Python SDK (breaking change): the parameters of `client.routes` have full names. `tid` is `turn_id`, `gid` is `group_id`, `pid` is `project_id`, `iid` is `iteration_id`, `idx` is `index`, `vid` is `voice_session_id`, and `aid` is `activity_id` or `attachment_id`. The `id` of `get_setting` and `post_setting_preview` is `setting_id`. The paths do not change.
- Python SDK (breaking change): `turn.attachments()` is removed; use `session.attachments.list(turn)`.
- Python SDK: each type that a public signature names has a public import. `blockether.vis.engine.types` is a public module with the wire records; it replaces the private `engine._types`. `blockether.vis.extension` adds `Node`, `Tools`, `HostFuture`, `ChangeFuture`, `ShellLogs`, `ShellStartOptions`, `JailedShellStartOptions`, `LiveOptions`, `MethodDecorator`, `AttachmentFigure`, `AttachmentImage` and the board and canvas field types. `blockether.vis.engine` adds `CouncilWatch`, `HostFuture`, `OutputAttempt`, `OutputProblem`, `SessionPollingEvents`, `SessionStreamOptions` and `StreamOptions`. `blockether.vis.evals` adds `RoundSummary` and `UsageTotals`.
- Python SDK docs: `sessions.restore` and each speech change need a bound session or a session ID in an extension. Without one, the gateway refuses the call.
- Extensions: an extension that uses a removed SDK name does not load in Vis 0.7.0. These versions use the new names: `vis-lang-interface` 4.3.3, `vis-lang-python` 1.20.2, `vis-lang-clojure` 1.20.31, `vis-lang-javascript` 0.2.9, `vis-spel` 0.1.39, `vis-decisions` 0.6.6, `vis-music` 0.2.2, `vis-optmem` 0.7.5, `vis-graphify` 0.18.4, `vis-reel` 0.1.7 and `vis-podcaster` 0.3.3. After you update Vis, update each extension with `vis-agent extension update`, or run `vis-agent extension sync --project --trust` for the extensions of a project.
- Python SDK (breaking change): import view records from `blockether.vis.engine`. Vis removes `blockether.vis.views` without an alias. Use `InputViewRecord` and `LiveViewRecord` in place of `InputView` and `LiveView`. The other record names stay the same.
- Extensions: `vis.sessions`, `vis.session` and `vis.models` now use the classes of the HTTP SDK. Their types are `ExtensionSessions`, `ExtensionSession` and `ExtensionModels` of `blockether.vis.engine`; `Sessions`, `Session` and `Models` extend them. The extension types have only the calls that the gateway permits for an extension. `vis.sounds`, `vis.models.limits`, and `views`, `keybindings`, `speech`, `client`, `group.set` and `group.clear` of `vis.session` are removed from the extension surface, because the gateway refused them with status 403. If you omit `session_id` in `vis.sessions.inspect()`, the method reads the bound session. A gateway client needs a session ID. `vis.sessions.inspect` now raises `GatewayError` for a missing session or an invalid selector. Before, the result had no `session` or had an `error` field. `vis.sessions.create(is_child=False)` now sends `is_child` as `false` in the request.
- Python SDK: each public function, method and property of `blockether.vis.extension` and `blockether.vis.engine` now has a return type. Pyright and IDEs show the real type in place of `Any` or no type.
- Prompt: the core prompt is 1,688 characters, down from 4,038. It has the sections `## Work` and `## Python` and no states. The sandbox block is three lines. The runtime and `doc()` give the limits that the prompt gave before: the clip of a long output, the 300 s block limit and the directory walk limit. The Shell section shows `run(cmd)`.
- Extensions: the functions of `blockether.vis.extension` are now in namespaces, and the old names are removed without aliases. A plural namespace holds records with IDs, and a singular namespace holds the one value of its owner. After `import blockether.vis.extension as vis`: `register_extension` is `extension.register`, `method` is `extension.method`, `sequence` is `extension.sequence`, `publish_activity` is `activity.publish`, `ask` is `views.ask`, `live` is `views.open`, `shell` is `shells.start`, `jailed_shell` is `shells.start_jailed`, `ok` is `slash.ok`, `err` is `slash.error`, `block` is `hook.block`, `repair` is `hook.repair`, `with_env` is `hook.env`, `workspace_root` is `ctx.workspace.root`, `workspace_files` is `ctx.workspace.files`, `project_root` is `ctx.project.root`, `host_env` is `ctx.env.host`, `call_env` is `ctx.env.call`, `tool_call_provider` is `ctx.provider`, `is_detached` is `ctx.is_detached`, `python_environment` is `python.environment`, `python_dependency_sync` is `python.dependency_sync`, `python_runtime` is `python.runtime`, `reveal` is `secrets.reveal`, `forget` is `secrets.forget`, `write_private_file` is `secrets.write_file`, `list_sessions` is `sessions.list`, `read_session` is `sessions.inspect`, `attach` is `attachments.create`, `list_attachments` is `attachments.list`, `get_attachment` is `attachments.get`, `read_attachment` is `attachments.read`, `show_attachment` is `attachments.show`. `vis.notify` is `vis.notice.info`, `vis.notice.success`, `vis.notice.warn` and `vis.notice.error`. `vis.log(level, message)` is `vis.log.trace`, `vis.log.debug`, `vis.log.info`, `vis.log.warn` and `vis.log.error`. `vis.shell(op="attach", id=...)` is `vis.shells.attach(id)`. `vis.run(request)` is `vis.sessions.create().run(request)`. `vis.strings_of` is removed. `vis.sessions.list()` returns the page of the gateway with `sessions`, `has_more` and `next_cursor`, as `client.sessions.list()` does. An extension that uses an old name does not load. Install the release of the extension that names this change.
- Python SDK: the typed calls of the client are in namespaces, and the old names are removed without aliases. On the client: `create_session` is `sessions.create`, `session` is `sessions.handle`, `list_sessions` is `sessions.list`, `restore_session` is `sessions.restore`, `snapshot_info` is `sessions.snapshot_manifest`, `session_options` is `sessions.options`, `models` is `models.list`, `model_limits` is `models.limits`, `groups` is `groups.list`, `create_group` is `groups.create`, `group` is `groups.ensure`, `update_group` is `groups.update`, `delete_group` is `groups.delete`, `apps` is `apps.list`, `app` is `apps.get`, `app_action` is `apps.action`, `attach_app` is `apps.attach`, `web_brand` is `brand.get`, `set_web_brand` is `brand.set`, `clear_web_brand` is `brand.clear`, `agent_name` is `agent.get`, `set_agent_name` is `agent.set`, `machine_name` is `machine.get`, `set_machine_name` is `machine.set`, and `machine.clear` is new, `speech_events` is `speech.events`, `voice_events` is `speech.transcription_events`. On a session: `attachments` is `attachments.list`, `upload` is `attachments.create`, `download_attachment` is `attachments.read`, `model` is `model.get`, `set_model` is `model.set`, `input_views` is `views.list_inputs`, `live_views` is `views.list`, `live_view` is `views.get`, `view_action` is `views.action`, `answer` is `views.reply`, `attach` is `views.attach`, `keybindings` is `keybindings.list`, `run_keybinding` is `keybindings.run`, `set_group` is `group.set`, and `session.group.get()` and `session.group.clear()` are new. On a session, `session_speech_events` is `session.speech.events` and `session_voice_events` is `session.speech.transcription_events`. On an `Agent`, `register_extension` is `extensions.register` and `update_extension_prompt` is `extensions.set_prompt`. `client.sessions.list(search, limit=..., cursor=...)` also searches, and its page has `next_cursor` and `has_more`.
- Session introspection (#520): `read_session(id, turn=N)` gives one turn: the full request, the final answer and one row for each step with its model. A long answer continues with `answer_next_offset`, and its printed line gives the length and the call that reads all of it. Before, the call gave the list of turns again, and the agent needed `view="full"` to read a final answer.
- Session introspection (#520): `print` of a `read_session` result shows the facts of its view: the request and its Council entries, the final answer, the steps, the selected and the actual model, the token counts, the events or the block output. A Council entry that fits is in quotes, and a clipped one shows its full length. Before, most views printed only their field names, so the agent printed the raw data.
- Session introspection (#520): each row of the turn list has the start of the final answer (`answer_preview`). A turn that Council started shows the start of its Council entry. The turn list and `view="council"` show each subagent with its result.
- Session introspection (#520): one block read gives all its output with `limit=stdout_chars`. Before, a read gave at most 65,536 characters. The clip line of a long output names the turn, the step and the block to read.
- Session introspection (#520): `read_session` refuses a selector that the view does not use, and a `turn` that is not a positive integer. `list_sessions` refuses an unknown `cursor`. `answer_next_offset`, `stdout_next_offset` and `next_offset` are `None` on the last slice.
- Session introspection (#520): a view of one turn names that turn. Its result has `selected_turn`, and its printed header shows it, for example `(events, turn 2)`. Before, the agent read the same events again to make sure of the turn.
- Session introspection (#520): `read_session(id, search="words")` finds a fact in one call. It gives each line of a request or an answer that holds every word, with its turn and its offset, newest turn first. With `view="blocks"` it searches the code and the output of the blocks. If no line holds every word, the lines with the most words match. The result gives the number of turns that the search read, and tells the reader to add a word when more lines match than it shows. A subagent uses it on the session of its parent. Before, a subagent read the turn list, then the turn, then all of a long answer to find one sentence.
- Subagents (#520): a subagent that lacks a fact reads the session of its parent with `read_session(session["agent"]["parent_id"])`, then with `turn=N`. This works when the `introspection` setting is off, for the parent session only.
- Subagents (#520): the host closes a delegated task with the final answer of the subagent. The subagent sends no Council reply. Before, Vis refused the end of the turn until the subagent sent a reply, and a subagent used 5 steps for a task that needs 2.
- Subagents (#520): the record of a subagent has `outcome`, and its printed line shows it. A verifier that ends without `council.result(text, outcome=...)` gets one reminder. If it ends again without an outcome, its record is `failed` with a warning.
- Subagents (#520): a file that a write grant names is no longer in `session["workspace"]["filesystem_roots"]` of the subagent. The grant stays in `session["access"]["filesystem"]["write_rules"]`. Before, the list showed the file as a working directory, and a subagent used one step on a path that does not exist.
- Subagents (#520): a leader that cancels a subagent no longer has to answer the open question, budget request or file request of that subagent. This also holds when the leader starts the subagent again: only a request of the new task needs a reply. Before, Vis refused the end of the turn until the leader replied to the cancelled subagent.
- Jail (#520): Vis grants its own state directory, which is `~/.vis` or the value of `VIS_HOME`. Before, a Vis with its own `VIS_HOME` also gave its agent read and write access to `~/.vis`, so an isolated run could read the sessions and logs of the operator. The file tools, such as `ls` and `grep`, obey the same rule.
- Council (#520): `doc("council.publish")` says to omit `ping` for no ping. Before, the page said "none", and an agent sent `ping="none"`, which Council refuses.
- Evals (#520): the task verifiers find a file write when a conditional expression selects the path.
- Council (#520): a reply that is due shows in one place, the Council notice. It stays there after a fold and after a restart. Before, the session block repeated it.

## [v0.6.0] - 2026-11-28

### Added

- Configuration: `python.dependency_sync: never` keeps a prepared Python environment unchanged. The Python language tools then install nothing before they start project Python. The default `auto` installs the dependencies of the project. Extensions read the value with `vis.python_dependency_sync()`.
- Extensions: `vis.Extension(prompt_audience="leader")` keeps the prompt of an extension out of each subagent. Use it for instructions that only the session of the person can follow, such as the rules of a memory across sessions. `prompt_audience="subagent"` gives the prompt only to subagents, for instructions about delegated work. The default `"all"` gives the prompt to each session. An application extension of the SDK can set it too.
- Examples: `examples/factory/` is a minimal durable software factory: one Python process next to one Vis gateway. It has workflows with cron and event triggers in their code. The database keeps the workflow code with versions, and the code changes in a Vis project of its own. A workflow names its model in its code, and a person can select another model of the gateway on the Workflows page. It has pages for the runs, the workflows, the suggestions and the memory, Vis web for the sessions, a team memory and a personal memory for `vis-optmem`, and typed tools for a session. A workflow reads each idle session and suggests follow-up work, which a person can discuss, accept or decline. One database holds all records: SQLite, PostgreSQL or Cloudflare D1. `deploy/install.sh` installs it on one Linux machine with systemd.

### Changed

- Prompt: the core prompt is 4,038 characters, down from 4,871. The `## Calls` and `## Context` sections give each call one time. The Shell section shows the common shell call, so the agent no longer reads `doc("shell")` before its first command, and the `doc("shell")` page is 60% shorter.
- Subagents: a new subagent gets the system rules and a short tail of the conversation of its parent: the newest requests, fold gists and complete answers, each one whole, in at most 2,000 tokens. Before, it got the whole conversation without tool work. It does not get the session block of the parent, the session introspection guide, or an extension prompt with `prompt_audience="leader"`. A subagent that lacks a fact asks its parent one time with `council.ask`, so put each fact that a task needs in the task. The experimental setting `subagent_handoff` is removed.
- Session introspection: a printed row of `read_session`, `list_sessions` or `get_session` omits its empty fields. The fields stay in the data: `row["error"]` and `row.get("error")` still give `None`. The same applies to the nested maps of other tool results.
- Logs: the svar stream progress profile records the time until the response headers arrived (`headers-ms`) and the provider request ID (`request-id`). A long wait before the first token now shows if the provider held the request or sent nothing on an open stream. Svar is pinned at 0.7.251.
- Models: OpenAI Codex accepts an explicit `gpt-6.1-sol` again, with a 272K prompt budget. Model lists still hide it as an older model. GPT-6 Astra and older Codex models stay retired. Svar is pinned at 0.7.252.
- Extensions: vis-lang-interface is pinned at 4.3.1, vis-lang-clojure at 1.20.29, vis-lang-python at 1.19.1 and vis-lang-javascript at 0.2.7. Vis lists vis-music and vis-lang-javascript as official extensions.
- Evals: the check keys `max_patch_calls_per_file` and `max_patch_refusals` are removed, because the `patch` tool no longer exists. The grader now refuses a `checks.json` that has them. `grade.json` no longer has `used_patch` and `edit_path`.

### Fixed

- Live speech: speech no longer falls behind when one local speech model step takes more than 2 seconds. The gateway keeps all admitted speech. The Companion tells you that the local speech model prepares until live speech is ready.
- Subagents: a child that a provider failure other than a 429 stopped now has `error` with the code `provider_failed`, the provider message and the working `alternatives`. Before, its `error` was empty.
- Session introspection: `doc("read_session")` and `doc("list_sessions")` show their keys again (`view`, `turn`, `iteration`, `block`, `offset`, `limit` and `cursor`). Before, the signature named only the first argument.
- Council: the agent guidance tells how to add to a thread (`thread_id`) and read it. Before, the agent used `reply_to` for its own thread and Council refused the message.
- Tasks: a Task that ended before the Python worker stopped keeps its record. Before, a read, a cancel or an acknowledge of that Task answered `404`, while the client still showed its card.
- Session introspection: the hint of a clipped result tells how to read the next slice of the saved output (`offset=b.get("stdout_next_offset")`, `limit` to 65536), and `doc("read_session")` says that the last slice has no `stdout_next_offset`. Before, the agent read 4096 characters in each call and got a `KeyError` at the last slice.
- Subagents: `doc("council.run")` names the roles that a task can have (`research`, `implement` and `verify`). Before, the agent could learn them only from the error of a refused call.
- Gateway: `vis-agent gateway status` and the other commands on the same machine find a gateway that is bound to an IPv6 address (`--host 2001:db8::1`). Before, they made an address without brackets, the request failed, and the status said `gateway stopped` while the gateway ran.
- Gateway: `vis-agent gateway pair`, `vis-agent gateway status`, the start line of the gateway and the pairing page put an IPv6 address in brackets (`http://[2001:db8::1]:7890`). Before, a gateway that was bound to an IPv6 address printed `http://2001:db8::1:7890`, and a device could not open the pairing link. `--advertise` also accepts `[2001:db8::1]:7890`.

## [v0.5.35] - 2026-11-27

### Added

- OpenAI Codex: choose Normal, Fast, or Ultrafast below the message input. Speed no longer appears in settings. Vis estimates Ultrafast at 6 times the standard cost.
- Apps: the new `media` node (`vis.ui.media`) plays a sound or a video from bytes, a file or a web address in the terminal, the Companion and the web app. With `before`, it also plays the old version. One sound or video holds at most 8 MiB, and all media in one app hold at most 16 MiB. Review plays the old and the new version of a changed sound or video.
- Apps: a `diff` node takes `previews` (`vis.ui.diff.preview(path, node)`). Each client shows the picture, sound or video of a changed file under the header of that file. Review shows its changed pictures, sounds and videos there and no longer has a separate list of them.
- Provider: Google Antigravity (`antigravity`) signs in with a Google account and sends requests to the Cloud Code endpoint. Vis offers the models of the account, such as Gemini 4 Hydrogen, Gemini 3.8 Flash, Claude Opus 4.6 Thinking and GPT-OSS 120B, and takes their limits from the live model list. The provider limits show the remaining quota of each model pool (Gemini, Claude and GPT-OSS) and when an exhausted pool resets. Svar is pinned at 0.7.249.
- Gateway: `POST /v1/sessions/:sid/tasks/:task-id/acknowledge` marks a finished Task receipt as read. The Python sandbox marks receipts as read when it reads the Task outcome.

### Changed

- Apps: the `group` node is removed. Use the layout nodes `flex`, `grid`, `section`, `collapsible` and `card`. Section, card, dialog and Ask frames have square corners in the Companion, the web app and the terminal app.
- Python SDK: the `multiselect` field and `vis.ui.select.many` are removed. Use `select` with `is_multiple=True`. Its answer is a list of option values in option order. The Companion and the terminal app use the option value, not the label, to keep a selection.
- Tasks: shell handle fields give the start or final snapshot. Call `sh.snapshot()` for the current process state. Sandbox shell and subagent Tasks no longer have a `wait` method. Read `child.record()` for the current subagent record.
- Python SDK: use `await asyncio.wait([sh], timeout=seconds)` for shell handles in async code, as in the sandbox. Use `concurrent.futures.wait([sh], timeout=seconds)` in a plain `def`.
- Live views: wait for `view.changed()` with `asyncio.wait`. `view.events()` now reads new events without waiting.
- Gateway: a turn cancel when no turn runs, or when the turn already ended, returns `accepted: false` with the reason `no_running_turn` or `not_running`. The terminal app, the Companion and the Python SDK show this answer.
- Extensions: vis-lang-interface is pinned at 4.2.4, vis-lang-clojure at 1.20.27, vis-lang-python at 1.18.10 and vis-lang-javascript at 0.2.5.

### Fixed

- Shell: on Linux, a quiet shell now gets the note **No output and almost no CPU**. Before, the CPU used at the start hid the note, because Linux `ps` gives the average CPU share over the life of the process.
- Shell: a new `shell()` for the same command no longer returns a shell that is stopping. Before, it could return a handle that was stopped with exit 143.
- Provider: the first turn on a provider whose model limits come only from its live model list no longer stops with **Model limits unavailable**. Before, Vis asked for the prompt cache identity before it loaded that list.
- Provider: when a provider says that a quota is exhausted or rate-limited and gives the time until the reset, the error card tells the user how long to wait. Svar now reads this time from a Google error body. A Google per-minute throttle is no longer shown as an exhausted account.
- Provider: when Vis cannot load the live model list, the error card shows the real cause. Before, it showed **Model limits unavailable**.
- Provider: a provider error no longer keeps the sent request with its bearer token in the error data.
- Provider: `vis-agent providers logout` fails when it cannot delete the sign-in file of Antigravity, Anthropic, GitHub Copilot, OpenAI Codex, or a provider with an API key. Before, it reported success while the credential stayed on disk.
- Provider: a used-up ChatGPT Codex plan window is shown as an exhausted quota with its reset time. Before, Vis retried it as a short throttle. A used-up Claude subscription window also shows its reset time, and Vis does not retry inside it.
- Gateway: one live event frame holds at most 1 MiB. A larger event becomes an `event.elided` marker, and the terminal app, the Companion and the Python SDK read the session again. They keep newer live data. Before, a very large event could stop the stream, or the client reconnected at the same cursor again and again. Task replay pages are now limited by count and by bytes.
- Shell: `shell()` checks its start options, the project environment, the working directory and the spawn rules before the process starts. A wrong option now fails at once, and no process starts.
- Tasks: when a Task that a sandbox block waits for is cancelled, Python gets `asyncio.CancelledError`, and a live view that the Task opened closes. Before, Vis interrupted the whole block with a `RuntimeError`.

## [v0.5.34] - 2026-11-24

### Added

- Board app: the Board is now one global app that shows the boards of all projects, with a project filter. Its columns follow the work flow: Backlog, Review, Ready for implementation, Implementing, Verification and Done. Old boards move their issues to the new columns. When a tool changes an issue, each open Board shows the change at once.
- Board app: a move to Implementing starts the work on an issue. The Board settings choose where the work occurs (a new git worktree, a new branch or the project folder), who gets the issue (a Vis agent session or a person), and the sync with GitHub or Linear. A move to Done closes the linked GitHub or Linear issue. A second start uses the same place and session again.
- Python SDK: `vis.GlobalApp` declares a global app. The gateway lists the app before it opens, and the first open starts the extension. The Companion shows each global app as an icon in the header. The terminal app lists the global apps under `C-x b o`, after the session apps. A callback of a global extension can create a session with a root, and can change only the sessions that it created.
- Python SDK: `vis.bus.publish` and `vis.bus.subscribe` send signals between the extension processes of one gateway, with the scope `global` or `session`. A topic has dotted words. A pattern can use `*` for one word and a last `#` for zero or more words. Vis publishes `vis.automation.changed`, `vis.automation.run.<status>` and `vis.session.deleted`, and only Vis can publish a topic whose first word is `vis`. Outside Vis, the SDK delivers signals in the same order and with the same limits as the engine.
- Python SDK: `vis.ui.toolbar` and `vis.ui.dialog` let an app make its own search, filters and forms. The Companion and the terminal app show them.
- MCP: Vis follows a task of the MCP Tasks extension to its result. It polls the task, answers each input request one time and cancels the task on an interrupt.
- MCP: Vis supports the MCP Skills extension. `apropos` finds each skill of a server as `<server>.skills.<name>`. `doc` loads its `SKILL.md`, and `doc("<server>.skills.<name>/<path>")` loads one of its other files. Each read checks the listing, the size, the SHA-256 digest and the frontmatter.

### Changed

- Board app: the package needs `vis-agent>=0.5.34`, the first SDK with global apps and `vis.bus`.
- Companion and terminal app: the global apps command `C-x b O` is removed. Use the header icons or `C-x b o`.
- Companion: the desktop sidebar has one fixed width of 26rem. The resize edge is removed.

### Fixed

- Speech: Parakeet transcription converts an attached recording to 16 kHz. Before, the recording kept its source rate, usually 44.1 or 48 kHz, and used three times the memory.
- Review app: the "Push to branch" field has its own id. Before, the gateway refused each change of the Review app view.
- Chat: a progress note no longer starts with a stray colon or ampersand.
- Companion and terminal app: the artifact lists show only files. Before, they also showed the live apps of the session.
- Companion: the board search and the Create button are in the app band, and Create is not cut off. The options of a select show the hand cursor. A list legend has a gap above the first setting card, and a folded card uses a larger text.

## [v0.5.33] - 2026-11-24

### Added

- Board app: a new session app that shows the issues of a workspace in columns. Drag an issue to a different column or to a different place in its column, also with touch on a phone. Make an issue in a column, and change or delete it in the issue panel. Search, filter by assignee, epic, label, priority or type, and group the board by assignee, epic or priority. The agent gets tools to list, make, change, move and delete issues. Each open board shows the changes of other sessions. Install the `vis-board` package.
- Python SDK: `vis.ui.board` shows a board in a live view. Its `move` and `edit` actions go to the owner of the view. The Companion and the terminal app show the board.
- Python SDK: `vis.OpHook(..., is_async=True)` runs a hook on a queue, so that the operation does not wait for it. Each op hook payload now has `session_id`, `turn`, `iteration`, `call_id`, `started_at` and, after the operation, `ended_at`.
- Review app: each snapshot keeps its turn, iteration and call. Snapshots are grouped by turn and iteration, with restore. A Git menu commits your own paths, pushes, pulls with rebase, rebases or merges on the base branch and opens a pull request. It never force-pushes and never skips hooks.

### Changed

- Python SDK: each `vis.ui` builder has one domain path. Use `vis.ui.table.column`, `vis.ui.table.row`, `vis.ui.table.group`, `vis.ui.scene.object`, `vis.ui.scene.mesh`, `vis.ui.picture.type`, `vis.ui.select.option`, `vis.ui.select.many`, `vis.ui.app.shortcut`, `vis.ui.limit.bound`, and `vis.ui.limit.fit`. The old flat names are removed. An extension that uses an old name fails until you change the call.
- Review app and Board app: the packages need `vis-agent>=0.5.33`, the first SDK with these paths.
- Launcher: `vis-agent update` runs each new binary one time, so that the macOS check of a new executable occurs during the update. Before, the first gateway start after an update waited about 2 seconds for it.

### Fixed

- Review app: the first block after a gateway restart no longer stops after 300 seconds. The review hook replays only new checkpoints and compares large files in smaller parts.
- Companion: on a phone, a back swipe from a subagent shows its leader session under it (#517).
- Companion: the desktop reads the token of the local gateway again after a 401. Before, it stayed at "Reconnecting" after a gateway restart with `--pair`. Clients with different tokens no longer share a capabilities read.

## [v0.5.32] - 2026-11-24

### Added

- Sessions: each session has a scratch directory for shell and Python temporary files. Vis removes unused scratch files after 7 days without a turn and warns the agent above 10 GiB (#513).

### Changed

- Storage: the store is smaller. Activity search matches the stored invocations of one history, so the `activity_invocation.search_text` column is removed: it held a plain copy of each presentation, 2.4 GB of a 17 GB store. Search now also finds text after the first 4096 characters of a long output. A long history is searched on more than one core, so a search of 1800 invocations takes approximately 5 ms. A single form no longer keeps a second copy of its iteration code, older tool calls are stored with zstd, and each distinct root list of request health is stored once. The janitor rewrites an older store in the background. An older Vis cannot open the store after this version opened it.
- Extensions: the gateway removes old extension versions every 3 days, in the global extension folder and in the extension folder of each project. It keeps the same versions as `extension sync --prune`: the active version, one rollback version, and each version that a running Vis process uses. Before, old versions stayed until a manual `sync --prune` (#509).
- Provider: Z.AI Coding Plan providers (`zai-coding-plan` and `zai-coding`) offer GLM-5.4, the new multimodal GLM flagship. The direct Z.AI API does not offer it yet. GLM-5.3 Flash stays the default model. Svar is pinned at 0.7.246.
- Storage: the janitor gives free space back in short steps. A new store uses incremental vacuum: each step frees at most 1024 pages in its own short write transaction, and a pass stops after 2 seconds. Writers wait for one step at most. Before, a full `VACUUM` held the write lock for minutes on a large store and stopped the turns of all sessions. An older store gets one full `VACUUM` that converts it, only when it is at most 2 GiB. A larger older store keeps its free pages, and SQLite uses them again.
- Terminal app: the agent team and the message queue show in frames above the prompt. `C-x b a` opens the agent table and `C-x b l` the timeline. On a short terminal, the open team frame shows fewer rows, then folds, so that the transcript keeps its rows.
- Companion: Capacitor 8.6.2. On iOS, the app uses the scene life cycle that the iOS 27 SDK requires. Before, an iOS 27 build stopped at launch.

### Fixed

- Companion: hands-free voice continues when you open a different session or the session list. Before, a change of session ended the voice. The voice belongs to the device: when you go back to its session, its panel shows the same voice again. While the voice runs in a different session, a bar names that session and gives Open session and End. A device runs only one voice. In a different session, the microphone button tells you to end the voice first. You can send typed messages in other sessions while the voice runs.
- Gateway: a restart no longer makes a parked turn loop with a prompt that does not change. A stop answers before the old gateway exits, so the new gateway started while the old one still owned its parked turns, and no gateway resumed them. The user then sent new turns, and a later restart resumed the old turn. The folds of the newer turns hid each new step of that turn, so the model repeated the same call up to the iteration limit. Now the new gateway resumes the parked turns when the old gateway exits. A parked turn of a session that has a newer turn becomes interrupted, and a fold of a later turn never hides a step of the running turn.
- Gateway: `vis-agent gateway stop`, a restart and an update now wait up to 20 seconds until the old gateway process ends, and only then say that the gateway stopped. Before, a stop answered while the old gateway still parked its turns, so a new gateway could start next to it (#514).
- Gateway: a parked turn no longer stays running when a user turn takes its session first after a restart. The parked turn waits until that turn ends. Then it becomes interrupted when a newer turn is stored, else it resumes. Before, it stayed running until the next restart, and the terminal app did not show its request (#514).
- Turns: a turn stops with an error when the model gets the same request 3 times after steps that ran tools. Each step adds its results to the next request, so a repeated request means that the model cannot see its steps. Before, such a turn repeated the same step more than 1000 times (#514).
- Context: the fold rule now also applies when the user asks for a fold. It tells the model to copy the key from the `# tN/iK` line of its last tool result, and gives an example. A refused fold names the key of the last completed step, so the next try uses a correct key.
- Extensions: `vis.tool_call_provider()` now returns the provider in a real turn. Before, a tool and a before hook got `None`. The value is the full provider ID, such as `external/prod`. A thread that the extension starts and a later callback, such as a `vis.live` event, get `None` (#507).
- Extensions: `/reload` and the agent of a session in the project name each package that a load kept at its installed version, with the error of its declared version. Before, only the gateway log showed it, and a project used an older version without notice (#504).
- Extensions: a broken Extension Center reply, for example a cut-off response or a release with a bad revision, fails only its package. A load keeps a valid installed version of that package with the status `kept`. A corrupt installed receipt also fails only its package. Before, these errors stopped the sync, and the load dropped all extensions of the project folder (#504).
- Storage: a pooled database connection is removed after SQLite ends a transaction by itself. Before, the pool kept that connection, and each later read or write on it failed with `cannot rollback - no transaction is active`. On 2026-11-23 this stopped the turns of all sessions until a gateway restart.
- Extensions: an after hook does not run when its turn was cancelled or its session ended. A callback failure in the log names the exception class and up to 4 causes, with secrets removed.
- Voice: in voice mode, Vis speaks the progress note of a step before its code runs. Before, you heard the note only after the code ended. Hands-free mode uses the Pocket voice that you selected (#510).
- Python: an update removes the interpreter copies and the extension environments of the replaced interpreter build. Before, approximately 6 GiB stayed for each update (#511).
- Gateway: the first turn of a new session no longer reports that its Python context is retired. When the project extensions became ready during the start of that turn, the turn checked the replaced environment and started a fresh one.
- Companion: Back in a subagent session opens its parent session (#516).
- Linux x64: images work again on Linux with a glibc older than 2.43, for example Ubuntu 22.04. Before, Vis could not load its image library there, so attached HEIC and AVIF pictures did not reach the model and the terminal app showed no images. Imaging is pinned at 0.1.17.
- Companion: an answer box shows a gap between paragraphs. Stop speech shows only while speech plays. A diff file without lines, for example a binary file, has no fold chevron.

## [v0.5.31] - 2026-11-23

### Added

- Extensions: `vis.tool_call_provider()` returns the provider that actually served the model reply of the tool call that runs now, after any provider fallback. Nested tool calls and before hooks get the same provider, so a hook can refuse a tool for a provider before the tool runs. The value is `None` for a call that no model reply started, and when the route is not known (#507).
- Gateway: while a turn waits more than one second for its extensions, `turn.progress` sends `extension_wait` with the stage (`waiting` or `preparing`), the start time, and the package. The terminal and the Companion app show "Waiting for extensions" or "Preparing extensions" with the time (#498).
- Extensions: `vis.run(..., is_child=True)` and `vis.sessions.create(is_child=True)` make a child session of the bound session. A child session is not in the session list, and Vis deletes it with its parent. The usage of the parent shows the cost of its child sessions in a separate Extensions part, in the Companion app and in the TUI. The AI review of vis-review runs in a child session.
- Extensions: `vis.SessionApp(..., roles=("leader",))` lists a session app only in sessions of these agent roles.
- vis-review: a subagent session does not show the Review app. The Review app of the leader shows the changes of its subagents as its own changes, and its undo can remove them.
- Terminal: a canvas board has a map. Press `F4` (or `m` in an app, when the app does not use `m`) to change between the list and the map. The map shows the items as boxes in their frames, with the arrows between them. Pan with the arrow keys, `hjkl`, a mouse drag, the wheel, Shift and the wheel, or a sideways touchpad swipe. Zoom with `+`, `-`, or Ctrl and the wheel, about the pointer or the selected item. `0` fits the board, and `End` goes back to the camera of the owner. `Tab` moves to the next item, and the camera moves to it with a short glide. A locked board does not move, and `Tab` stays on the items that you can see.
- Live views: people comment on the items of a canvas board. A comment starts a thread on its item, and one item can hold more than one thread. A mark on the item shows the number of comments and the state of the thread. Your code reads the threads with `board.threads` and answers with `board.reply(...)` and `board.resolve(...)`. The Companion app and the TUI show the threads.

### Changed

- Extensions: a private environment of an extension holds only the packages of the extension. Before, it also held the packages of the Vis SDK, which the shared SDK already gives. The Reel environment went from 95 packages and 236 MiB to 1 package and 52 MiB (#498).
- Live views: the `comment` kind of a canvas item is removed, with the `author`, `is_resolved`, and `comments` keys of an item. Put a thread on the item.
- Python SDK: the canvas builders are in `vis.ui.canvas`: `vis.ui.canvas.card`, `.shape`, `.note`, `.frame`, `.text`, `.edge`, and `.picture`. `vis.ui.canvas_card` and `vis.ui.canvas_edge` are removed. Use `vis.ui.canvas.card` and `vis.ui.canvas.edge`.
- Live views: each text of a canvas node has a largest length. An ID, a title, and the label of the board hold at most 200 characters, and a message holds at most 4,000 characters. A board holds at most 100 threads of 50 messages. Vis refuses a larger value and keeps the board as it was.
- Live views: the Companion app and the terminal show the text of a canvas item as full Markdown, as they show a message of the session. Headings, lists, task lists, tables, code blocks, diagrams, quotes, and links show in the item.
- Companion: a large canvas board zooms, pans, and changes between near and far without stops. On a board of 200 items with long Markdown text, a step of a zoom takes less than 60 ms instead of about 300 ms, and the change to a far view takes about 20 ms instead of about 300 ms. An item with a diagram or a picture gets its full height when the content loads.
- Companion: a large canvas board opens faster. The app lays out the largest board, 200 items with 16 arrows each, in less than 100 ms. On a board of that size, a long arrow can go in a straight line.
- Live views: the default route of a canvas arrow is `elbow`. An elbow has only lines at right angles. It goes around the items and the other arrows, and it crosses another arrow only when no other way is free. In the Companion app, arrows into one item do not go on top of each other.
- Companion: a change of a canvas item that moves no item and no arrow, such as a progress, a tone, a colour, or the motion of an arrow, does not lay out the board again. The app draws again only the items and the arrows that changed, and the motion of the other arrows continues. On a board of 200 items, a progress step takes less than 1 ms instead of about 300 ms.
- Live views: a canvas holds each ID one time. An item and a thread cannot have the same ID, and Vis gives a new thread an ID that no item and no thread has. Before, `canvas.remove(id)` removed the item and the thread of that ID.
- Live views: an item of a canvas holds at most one arrow from each source item. Before, the Companion app showed only the last arrow and the terminal showed all of them. The `after` builder of the Python SDK keeps the last arrow of a source.
- Live views: the `alt` text of a canvas recording must hold a visible character, and the time of a thread message is at most 8640000000000000 ms.
- Live views: the `alt` text of a new canvas picture must hold a visible character. A saved picture with an empty `alt` text still shows in the Companion app.
- Live views: Vis refuses a comment on a canvas item that is not on the board, and a reply on a thread that holds the largest number of messages. The Companion app and the terminal show the reason and keep the text.
- Live views: when the owner fills a thread after a person writes a reply, Send still sends the reply to the owner in the receipt. The thread keeps its messages.
- Live views: the owner can set a canvas `zoom` below 0.1, as the contract allows. Fit in the Companion app shows the full board also in a narrow panel.
- Terminal: an active canvas arrow and a canvas item with motion move one sign in steps of 100 ms. A board without motion does not draw again while it does not change.

### Fixed

- Extensions: when a changed pin in `vis.yml` cannot be installed, sync keeps the installed version of the package. Sync reports the package with the status `kept` and the gateway log shows a warning. Before, the extension stopped loading (#504).
- Extensions: new releases of first-party extensions reach the Extension Center in at most 15 minutes, without a manual dispatch (#504).
- Gateway: a new session in a project whose extensions are not prepared yet does not wait for them (#508). The session starts with the global extensions at once, and Vis prepares the project extensions in the background. The first turn gets the project extensions; it waits only for the part of the preparation that is not complete. In a new worktree of the Vis repository, session creation took 0.3 s instead of 12 s to 33 s.
- Extensions: a sync of an exact package version that is in the source cache does not read the package catalog. `--refresh` still reads the catalog (#508).
- Extensions: the first session in a new project folder, for example a new Git worktree, starts faster (#508). Vis keeps each fetched GitHub commit of an extension package in `~/.vis/package-sources`. Another project that declares the same commit copies it from there and does not run Git. In a new worktree of the Vis repository with five packages, the preparation took 4.2 s instead of 11.4 s.
- Context: a fold can now be the first call of a block, and the block continues after it, for example with tests. Before, the prompt asked for a block that only folds. `fold_session` now refuses a range that ends on the step that runs now, such as `"-t2/i2"` in step `t2/i2`, and resolves a key that reaches the current turn, such as `"t2"` or `"-t2"`, to the steps that are complete. Before, these keys also folded the running step, with the work after the fold, at the next request.
- Extensions: a turn waits only for the global extensions and the extensions of its own workspace. Vis prepares packages outside the shared extension lock and holds the lock only to publish them. A warm start runs no `uv`, also for an extension that uses only the shared SDK. In a test with four sessions, the first model request after a cold start came after 5.1 s instead of 14.1 s, after a warm start after 0.55 s instead of 2.6 s, and a turn in another workspace after 0.2 to 0.4 s instead of 6.8 s (#498).
- Extensions: a gateway start or restart does not stop the turns of all workspaces for up to 30 seconds while it prepares an extension (#498). Preparation compiled each Python file of the extension environment, also the environments of other Python builds, while it held the extension load lock. Preparation now compiles no bytecode. A worker compiles only the modules that it imports. With the dependencies installed, four sessions after a restart waited 1.6 seconds, not 7.9 seconds, before their turns started. An explicit `vis-agent uv sync` still compiles the environment. A cancel also stops a turn that waits for the extension load lock, and the turn ends at once.
- Gateway: a refused request body (a 400, 413, or 415 answer) gets `Connection: close`. Before, the gateway could close the connection without this header, and the next request of the client on that connection failed.
- Terminal: a selected item on the canvas map shows the sign `●` before its title. Before, only a colour marked it, and some themes showed no difference.
- Terminal: a sideways touchpad swipe does not scroll down. Lanterna 3.1.5-vis.65 reports it as a horizontal wheel step, and it keeps Shift, Alt, and Ctrl on a mouse event.
- Companion: when the owner changes the camera of a canvas or locks it, an active mouse drag or a pinch on Safari stops. Before, the gesture could change the new camera again.
- Companion: Fit keeps the full canvas board in view when the panel changes size or the board changes, also when the owner sets a different camera.
- Companion: after a cancelled drag on a canvas, the next press of a toolbar button works.
- Companion: when a canvas change arrives during a reconnect, the app reads the view again. Before, the app could show a log line two times.
- Python SDK: when a batch sets `is_selectable` of a canvas to false and then to true, the selection is removed, as in the engine.
- Companion: on a dense canvas board, an arrow at right angles does not go through an item when the search for its way runs out of steps. A second, simpler search finds a way that can share a line with another arrow or cross it.
- Companion: the boxes of a task list show in messages. Before, the page style hid them.
- Live views: `canvas.resolve(...)` does not remove a message that arrives while it runs. A resolution changes only the state of the thread that Vis holds at that time.
- Live views: a canvas that you change to `is_selectable: false` removes its selection. Before, Vis refused the change.
- Live views: an ID with spaces at its start or end stays connected to its frame, its threads, the selection, and its arrows.
- Live views: Python and Clojure accept the same Base64 picture data of a canvas, also without the `=` padding.
- Companion: each canvas arrow shows when an ID holds the sign `>`. Before, the arrows from `a` to `b>c` and from `a>b` to `c` showed as one arrow.
- Companion: the thread mark of a canvas shape is on its outline, as on the corner of a card.
- Companion: a new recording on a canvas item starts only when a person presses Play again.
- Companion and terminal: you can add a thread to the next message without a note, and remove that again.
- Companion: the progress, details, and badges of a canvas item show on each kind of item, as in the terminal.
- Companion: a frame under a frame that is too deep stands on the board, as in the terminal.
- Terminal: you can open and answer each thread of a canvas item, start a new thread, and select an item on a board that allows it.
- Terminal: a comment on a canvas item that a change removes stays in the editor. Before, Vis saved it on no item.
- Terminal: long Markdown words and lines of CJK text in a canvas item wrap inside the frame.
- Terminal: the cursor stays on its canvas item when a change adds or removes other items.
- Terminal: a group that holds a canvas keeps its title and its collapsed state.
- Terminal: an arrow shows only when its source item is on the board, and its sign shows its direction.
- Terminal: the editor of a canvas comment refuses text longer than the limit of the contract before it sends it.
- Live views: an owner patch that removes a thread and adds it again does not bring back the draft of the old thread.
- Live views: a saved canvas from before this version, where an item and a thread have the same ID, gets a new ID for the thread when Vis loads it. A remove of the ID then removes only the item. Vis, the terminal, and the Companion app give the same new ID.
- Live views: when a canvas stops and starts selection in one burst of changes, the clients clear the selection, as Vis does.
- Live views: a change of only the camera of a large canvas takes less than 1 ms in Vis instead of up to 100 ms.
- Python SDK: `canvas.reply(...)` accepts a no-break space, as Vis does. The canvas builders name a wrong `after` value, a wrong collection, and a second arrow source.
- Terminal: an arrow that is not active does not move. A canvas title that wraps keeps its space after the motion sign.
- Terminal and Companion: a canvas comment keeps the sequence number of the board at the time that you opened it. When another change comes first, Vis refuses the save, you keep your text, and you save again on the new board.
- Terminal: after an overlap or a gap in the changes of a view, the terminal reads the view again. Before, an overlap could stop the view and a gap left an old view.
- Terminal: the footer shows Enter only when its item is on the screen.
- Companion: on a narrow screen the comments panel is a dialog. It gets the focus, keeps it, closes with Escape, and gives the focus back to its button.
- Companion: on a locked board, the keyboard skips the controls that are outside the board view.
- Companion: a draft that arrives from another person does not replace the text that you write.
- Companion: a long arrow label is cut to the space between its items. A screen reader reads the full label.
- Companion: the text of a diamond and of the other shapes stays inside the shape. The comment mark does not cover the details of a small card.
- Companion: you can play a recording on a locked board that is zoomed out.
- Companion: the Fit and zoom controls in the dark theme and the title of an inner frame in the light theme have more contrast.
- Companion: a reply that holds only a no-break space is text, as in the terminal and in Vis.
- Companion: an emoji counts as one character of the limit of a canvas comment.
- Companion: a delivered comment keeps the canvas item that it is about.
- Companion: the board does not move when the mouse comes back after a release outside the board.
- Companion: a move of two fingers moves the board with the fingers. A zoom during a camera move keeps the point under the pointer.
- Companion: the canvas controls wrap on a narrow board and do not cover the comment button. The thread marks have a larger touch area.
- Companion: a card that gets the keyboard focus moves into the board view.
- Companion: canvas arrows stop their motion when the board is not on the screen.
- Companion: a zoom of a board with 300 items takes one frame at 60 Hz instead of two.
- Companion: an arrow at right angles goes around the items between its ends also on a full board.
- Terminal: Page Up, Page Down, Home, End, and the mouse wheel scroll a long canvas item to its end.
- Terminal: a large canvas board draws in less than 1 ms. Before, each frame laid out the board again.
- Terminal: canvas text and the comment editor stay inside the frame in a small terminal.

- Apps: when an extension takes an open app again, for example after `/reload`, the app shows the title, the description, the shortcuts, and the icon of the new declaration. Before, it kept the old title, description, and shortcuts. The app keeps its nodes, so the threads and the comment drafts of people stay.
## [v0.5.30] - 2026-11-22

Vis v0.5.29 was not published, because its native release check failed. v0.5.30 contains all v0.5.29 changes.

### Fixed

- Companion: the web build compiles again. The type of an exported transcript turn keeps all fields of the turn.

## [v0.5.29] - 2026-11-22

### Added

- Live views: canvas boards support shapes, notes, comments, nested frames, text, pictures, media, and captions. You can set item colors, borders, and motion, and set arrow routes, lines, and marks.

### Changed

- Agent: the model tool `python_execution` is now `py3`. The shorter name uses fewer tokens in each request. Old sessions replay, and an op hook that names `python_execution` still runs on `py3`.

### Fixed

- Python: the extension environments stay after a macOS update. Before, each signed release looked like a new interpreter, and the first gateway start installed every extension again (about 40 s).
- Gateway: each loopback connection to a native gateway logged `peer-check-failed`. The jail now declares its optional native calls.
- Providers: a TLS handshake that ends with a `protocol_version` alert is retried. Before, one such alert failed the turn. A server error that names authentication is retried too.
- Log: a stop logs the cancelled provider call and the interrupted tool call at the info level. Before, each stop added a false problem record.
- Review: the extension no longer logs a warning at each load.
- Export: a large HTML transcript opens without a hang. Chromium opens a 399 MB page in 0.7 s instead of 4.1 s, and the pages are smaller.
- Companion: split diffs line up the old and the new side in every hunk, and line numbers no longer cover code. The diff toolbar fits a phone and a side panel.
- Canvas: boards use square corners and solid shadows. Fit shows the whole board.
- TUI and Companion: agent rows keep the backticks of inline code.

## [v0.5.28] - 2026-11-22

Vis v0.5.27 was not published, because its native release check failed. v0.5.28 contains all v0.5.27 changes.

### Fixed

- Gateway: each finished turn is archived on disk again. Since a recent change, the archive could not store a turn, and the gateway read the turn from the database.

## [v0.5.27] - 2026-11-22

### Added

- Live views: a `canvas` node draws a graph of your own from cards with arrows between them. Vis puts the cards in steps. In the Companion app, people pan and zoom the board, and your code moves the camera with `zoom` and `focus`. A narrow window puts the steps from top to bottom. The TUI shows the cards as a list.
- Extensions: `vis.SessionApp` declares one app of an extension. Each session of a workspace that loads the extension shows the app in its list before a block runs. The app opens when you open it.
- Apps: when you open an app that a restart or a reload disconnected, Vis connects it again. An app can reopen itself after a reload with its `on_reload` hook.
- Apps: the owner of an app gets each changed draft. The Companion app shows the app status in the pane header.
- Review: each session shows the Review app from its start. Each changed image has a row and loads when you open it. The review keeps its state and its open findings.
- Projects: you can select and remove many projects at once.

### Removed

- Review: the `/review` command and the TUI key `C-x R`. Open Review from the app list: `C-x b o` in the TUI, Cmd/Ctrl+D in the Companion app.

### Fixed

- Gateway: the daemon does not stop while a turn runs a block.
- Companion: you can create a folder from a button in the field. Menu badges, the timeline toggle and the side panel show correctly.

## [v0.5.26] - 2026-11-21

Vis v0.5.25 was not published, because its release checks failed. v0.5.26 contains all v0.5.25 changes.

### Fixed

- SDK: the generated response types of the gateway pass the ruff format check.

## [v0.5.25] - 2026-11-21

### Added

- Review: a diff comment can cover a range of lines. In the Companion app, click and drag to select the lines.
- Review: the TUI and the Companion app put the saved review comments into the message composer, and the next turn sends them. The saved drafts of an app also go to the next turn as comments.
- Context: Vis reads `AGENTS.local.md` after `AGENTS.md`.
- Extensions: the `vis-lang-javascript` extension is available.
- TUI and Companion: the team line shows one status dot for each agent, in spawn order. It shows 3 dots at most, then `+N more`.
- Companion: the arrow keys move the selection in the session search.
- Companion: dictation shows on the lock screen and in a notification.

### Changed

- Council: Vis stores the time of each subagent and the clock of each team. The TUI and the Companion app only add the time of the work that runs now. The time adds up across Council pings and stops while no agent works.
- Council: the time of a task starts at its first model iteration. Before, the time in the queue counted as work. A cancel ends the task at once.
- Council: when you delete a subagent session, its row and its clock leave the team at once. An open subagent session gets each change of its team.
- Review: the review app has no Send button. Use the message composer.
- Janitor: cleanup and vacuum run on one background worker.
- Performance: the sandbox loads network modules on first use, the TUI keeps diff rows between frames, and session exports remove credentials faster.
- Docs: Getting started is now two pages, Overview and Quickstart.

### Fixed

- Council (#494): the form of a subagent shows in the session of its leader.
- TUI (#493): a retry of a session create makes the same session, not a second one.
- Extensions (#493): a load keeps the installed packages, and an interrupted sync removes its link. The log names the package that a load waits for and its slow step.
- Gateway: the reserved ports are free again when the proxy stops.
- Compaction: Vis tells you when a fold saved no tokens.
- SDK: the SDK sources pass Pyright again.
- TUI: the team block of a turn uses the message background.
- Companion: the menu of a session row stays open during a rename. The project folder field keeps the focus. The review diff shows its scrollbar and keeps its toolbar at the top. `.mjs`, `.cjs`, `.mts` and `.cts` files have syntax colors.

## [v0.5.24] - 2026-11-20

### Added

- Sessions: `vis-agent sessions export <SESSION-ID> --atif` prints the session as one ATIF v1.8 JSON document, with session metadata and subagent conversations. `vis-agent sessions import session.json` makes a new session from an ATIF document. The gateway (`GET /v1/sessions/:sid/trajectory.json` and `POST /v1/sessions/actions/import`), the TUI, the Companion app and the Python SDK (`client.routes.get_session_trajectory`) also export and import ATIF.
- Private links (#492): the gateway runs an HTTP CONNECT proxy for the domains in `gateway.proxy`. The proxy needs the gateway token. `GET /v1/proxy` and `GatewayClient.proxy()` give its settings. The Companion app opens a link to a covered host in a browser inside the app, which sends its requests through this proxy. Other links open outside the app as before.
- Companion: drag the right edge of the session list to change its width. The session list can be 960 px wide, and the live views panel 1200 px.
- Companion: `npm run package:desktop -- --live` builds a desktop app that loads the Vite dev server.
- Docs: YAML, TOML, INI and Markdown code blocks have syntax colors. The Extension Center also colors README code.

### Changed

- TUI and Companion: the team block of a turn starts folded to its team line. Click the line to unfold the table.

### Fixed

- Sessions: snapshot and ATIF exports replace credentials with `[REDACTED]`. This includes known values (provider keys, the gateway token, saved secret settings, credentials in the environment, `.env` and `environment:`) and credentials that their form shows: private keys, passwords in URLs, `Authorization` and `Cookie` values, well-known key and token formats, JSON Web Tokens, and base64 text that holds one of these. Before, a snapshot kept the stored rows unchanged.
- Sessions: an ATIF import keeps session metadata when you import the same file again, and saved tool call IDs are unique.
- Council: the TUI and the Companion show a team card in each turn that resumed a subagent, not only in the spawn turn.
- Review: when two sessions change one file, each session sees only its own lines.
- Companion: delete removes the archived sessions of a folder project. Before, the project came back after each delete.
- Companion: a starred session moves to the top at once.
- Companion: a new session focuses its composer on desktop, but not in the phone apps.

## [v0.5.23] - 2026-11-19

Vis v0.5.22 was not published, because its release checks failed. v0.5.23 contains all v0.5.22 changes.

### Changed

- Council: a task has no limit on the total number of subagents, and 32 can run at the same time. Before, a task could have 128 subagents, and 16 could run at the same time.

## [v0.5.22] - 2026-11-19

Vis v0.5.21 was not published, because its release checks failed. v0.5.22 contains all v0.5.21 changes.

### Added

- MCP: `vis-agent mcp` has the commands, arguments and messages of `claude mcp` in Claude Code: `add`, `add-json`, `add-from-claude-desktop`, `get`, `list` and `remove`. `--scope local`, the default, writes the private `.vis/config.yml` of the current directory. `--scope project` writes `.mcp.json`. `--scope user` writes `~/.vis/state.yml`. A local server wins over a project server, and a project server wins over a user server.
- MCP: Vis reads the servers of the `.mcp.json` of a project, in the Claude Code format. A server in `vis.yml` wins over the same name in `.mcp.json`.
- MCP: `vis-agent mcp add` takes `--client-secret`, which asks for the secret or reads `MCP_CLIENT_SECRET` and keeps it in `~/.vis/mcp-tokens`, and `--callback-port`, which sets the new key `auth.callback_port`. With this key, the sign-in returns to `http://localhost:<PORT>/callback`. `.mcp.json` maps `oauth.callbackPort` to this key.
- MCP: `vis-agent mcp serve` runs Vis as an MCP server on standard input and output, as `claude mcp serve` does. Its tools are the tools of the Vis agent, now `python_execution`. Each call runs in one Vis session of the current directory.
- Gateway: `POST /v1/sessions/:sid/run` with `{"code": "..."}` runs one sandbox block in a session with no model. It waits for a running turn of the session and answers `{"result", "is_error"}`. The Python SDK has `client.routes.post_session_run`.

### Changed

- MCP: `vis-agent gateway mcp` is now `vis-agent mcp`. `add` takes the arguments of `claude mcp add`. In your scripts, change `vis-agent gateway mcp add docs --url <URL>` to `vis-agent mcp add --scope user --transport http docs <URL>`, and `--headers "Name=value"` to `--header "Name: value"`. `vis-agent gateway mcp` stops with `Unknown command`.
- CLI: a one-shot run needs `-p` or `--print`, as in Claude Code: `vis-agent -p "Fix the failing test"`. Without it, words and run flags, such as `vis-agent "Fix the failing test"` or `vis-agent --json "task"`, stop with `Unknown command` and exit code 2. Before, they ran as a prompt, and a typed mistake used a model turn. In your scripts, add `-p` before the prompt.
- CLI: an unknown command, such as `vis-agent bogus --help`, ends with exit code 2, like each usage error. Before, it ended with exit code 1. A command that runs and fails still ends with exit code 1.
- Hands-free voice: the `hands_free_voice` setting is removed. Live voice is on for each gateway, and it is available when the local speech models are ready. The capabilities answer keeps `enabled`, which is always `true`, for released clients. A start does not return `409 voice_disabled`.
- Automations: one run of an extension automation can work for 180 minutes. Before, the limit was 30 minutes (#490).

### Fixed

- Automations: Vis no longer stops the turn of an extension automation after 6 minutes without output. The 180-minute limit of the callback is its only time limit. Before, the run failed with `java.lang.InterruptedException`, and the message named a provider that the run did not call. A cancelled run now stops its callback and ends as cancelled (#490).

## [v0.5.21] - 2026-11-18

### Added

- Sandbox: `defs["name"]` does the same lookup as `defs("name")`. Before, the subscript failed with `TypeError: 'function' object is not subscriptable`. The Python runtime is now at commit d20f31f.

### Changed

- Python SDK: `StdioEngineClient` replaces `LocalEngine`, and `HttpLocalEngineClient` replaces `LocalService`. `HttpLocalEngineClient()` is a client that starts or joins the shared local gateway when it connects, and `client.shutdown()` stops that gateway. `GatewayClient` stays. `Agent` takes the client as `client=`, not `execution_layer=`, and `agent.client` replaces `agent.execution_layer`. In your code, rename `LocalEngine` to `StdioEngineClient` and `execution_layer=` to `client=`.
- Python SDK: the base class `ExecutionLayer` is now `EngineClient`. The generated methods of the gateway routes, such as `get_session_usage()` and `post_settings()`, moved from the client to `client.routes`, an object of the new class `Routes`. In your code, change `client.get_session_usage(sid)` to `client.routes.get_session_usage(sid)`. The typed calls, such as `client.create_session()`, `client.speech` and `client.sounds`, stay on the client. `Speech` and `Sounds` take the client as `client`, not `layer`.
- Python SDK: a generated record type that had the name of an SDK class now ends in `Record`: `SessionRecord`, `TurnRecord`, `TranscriptRecord`, `SessionGroupRecord`, `SessionModelRecord`, `CouncilEntryRecord`, `CouncilMemberRecord` and `CouncilThreadRecord`. Before, `Session` and `Turn` were each a class and a `TypedDict`.

### Fixed

- Transcripts: a transcript leaves the bytes of a user attachment over 256 KiB in the store. The row keeps the name, the size and the words of the attachment. Before, one 32 MiB recording made each read of the transcript of its session a 44.8 MB response. The Companion app and the TUI read these bytes from `GET /v1/sessions/:sid/turns/:tid/attachments`, and `?id=<attachment id>` answers one attachment. The Companion app loads a picture, and an attachment of at most 8 MiB, with its message. A larger recording, video or file loads when you press it. The HTML export keeps each attachment.
- Live apps: Settings listed one app several times when the app had more than one key. An app can now declare `settings_name` (`vis.ui.app(..., settings_name=...)`). Apps of one owner with the same settings name share one pair of settings. The Review app uses one name for all its roots, so Settings show it one time.
- Sandbox: the limit of live sandboxes (`VIS_ENV_CACHE_MAX`) and the memory limit also stop the idle sandbox of a session with an open panel, header or app. Before, such a sandbox and its Python workers never stopped: one gateway kept 92 sandboxes with a limit of 8, and 205 Python workers used 35 GB. An open view still keeps its sandbox after the idle time.
- Python workers: one worker start has a limit of 60 s for the spawn, the connection and the first exchange. Before, a spawn that did not return blocked each turn of its session. A spare worker that its caller does not get is stopped. Before, it ran with no owner.
- Turns: a cancelled turn stops while the extensions build the session context. An extension that does not answer in 75 s is left out, and the gateway log names it (`ctx-contribution-timeout`). Before, the turn kept its thread and the gateway abandoned the session engine.
- Diagnostics: a hang report keeps the newest threads when the gateway has more threads than the report holds. Before, it kept the oldest threads, and the threads of the blocked turn were absent.
- Companion app: the time limit of an attachment upload, and of the read of a stored attachment, grows with the size of the data. The limit is 30 s plus the time that the bytes need at 128 KiB/s. Before, a 33 MB recording failed with `gateway did not answer within 30s` on a connection slower than about 1 MB/s.
- Companion app: the time limit of an artifact download, of speech audio and of a session export grows with the bytes that arrive. The download stops when it is slower than 128 KiB/s. Before, the limit was 30 s for the whole download: a 30 MB video needed 1 MB/s.
- Compression: the gateway compresses a stored diff, an app record and a live view record (`application/vnd.vis.diff+json`, `application/vnd.vis.app+json`, `application/vnd.vis.live+json`) for a client that asks for gzip. Before, the gateway sent these attachments plain. A diff becomes 4 to 6 times smaller.
- Compression: the Companion app sends an attachment as gzip when gzip makes it at least 10% smaller and the gateway inflates gzip. A recording that is compressed already stays plain. The gateway now lets a browser client read its `Accept-Encoding` header.
- Compression: the Python SDK asks a remote gateway for a gzip event stream and gives each event when the gateway writes it. The CLI asks a remote gateway (`--gateway`, `VIS_GATEWAY_URL`) for gzip answers. Before, the SDK stream and each CLI answer came plain. The CLI event stream stays plain.
- Diagnostics: the slow-request line of the gateway log has the length of the request body (`request-bytes`).
- Gateway: a JSON request body has a limit of 64 Mi characters, the same limit as an inflated gzip body. A larger body gets the answer 413. Before, only a gzip body had a limit.
- Gateway: `PATCH /v1/sessions/:sid/workspace/root` answers 400 for no path, a blank path and a path that is no directory, and 409 for a session without a workspace. Before, it answered 500.
- MCP: a saved OAuth token goes only to the origin (scheme, host and port) of the server URL of the sign-in. After you change the URL of a server to another origin, the server asks for a new sign-in. Before, the token of the old host went to the new host.
- MCP: the error for a server that does not connect shows the URL without user info, query and fragment. Before, a key in the query of the URL went to the model.
- Council: a notification that a rate limit holds stays held when the gateway stops. The gateway that starts gives it to its session. Before, the session never got it.
- Apps: a reader gets the changes of an app whose one frame adds a node and then changes it. Before, the reader read the whole app again.
- TUI: a tab that opens reads the body of each app one time. Before, the list of live views gave each body a second time.
- MCP: `inspect.signature` of a tool gives each argument the Python type of its schema: `str | None` for a value that can be null, `Literal[...]` for an enum, `list[str]` for an array with a member type, `int | float` for a number, and the type of a `$ref`. Before, an argument with a type list or `anyOf` had no type, an enum was `str`, an array was `list` and a number was `float`.
- MCP: an optional field of a form that a server asks stays empty when you clear its default. Before, the client put the default back into the answer.
- Hooks: an op hook can name an MCP tool with the hyphens of its server or of its tool. `figma-dev.*` and `figma-dev.get-issue` name the calls `figma_dev.*` and `figma_dev.get_issue`. Before, such a hook did not run.
- Settings: Keychain access, Filesystem access, Network access and Denied executables are under Process jail in Permissions, one step in. They are hidden while the jail is off. Before, each row was at the top level, next to Process jail.

## [v0.5.20] - 2026-11-17

### Added
- Companion: the theme **Auto** in Settings follows the color scheme of the system and changes with it. It uses the web standard `prefers-color-scheme`, so it works in a browser, in the desktop app on macOS, Windows and Linux, and on iOS and Android. **Auto** is the default. A theme that you chose stays. A stored theme that no longer exists follows the system. The desktop app no longer sets its window appearance from the theme, because that stopped **Auto** from following the system: the title bar follows the system for each theme. The launch screens of the iOS and Android apps follow the system: dark on a dark system. After an update on iOS, the launch screen can stay light until the device restarts one time. A theme choice in one browser tab applies in the other open tabs of that browser, with no reload.
- TUI: the theme `auto` in Settings follows the color scheme of the terminal. The TUI asks the terminal for its color scheme (`CSI ? 996 n`) and for its background color (`OSC 11`). A terminal with mode 2031 also reports each change, and the TUI changes with it. A terminal without mode 2031 is asked again every 3 seconds. When the terminal reports nothing, the TUI reads `COLORFGBG`, then the appearance of macOS, the desktop portal of Linux or the application mode of Windows through WSL, and reads the system again every 3 seconds. In an SSH session (`SSH_CONNECTION`, `SSH_CLIENT` or `SSH_TTY`), the TUI does not read the system of the remote computer. `auto` is the default. A theme that you chose stays. A stored theme that no longer exists follows the system. An open dialog or `C-x` band paints again when the system changes. The TUI uses Lanterna 3.1.5-vis.64.
- MCP: the client works with revision 2026-07-28 of the MCP specification and with the three released revisions (2025-03-26, 2025-06-18, 2025-11-25). It asks `server/discover` first on stdio and on Streamable HTTP. A server that does not know the method gets the `initialize` handshake. CI runs the client scenarios of the official MCP conformance suite with `bin/mcp-conformance`.
- MCP: a server can ask you for input in the middle of a tool call. The TUI and the Companion app show the question as a form, and the tool call waits for the answer.
- MCP: `transport: sse` selects the older HTTP+SSE transport. A server with a URL that refuses the Streamable HTTP request gets HTTP+SSE on the same URL.
- MCP: a sign-in that needs no person. `auth.grant` selects `client_credentials`, `jwt_bearer` or `enterprise_managed`. The client can sign a client assertion (`private_key_jwt`, with ES256 or RS256) and send DPoP proofs (RFC 9449). A secret is an environment reference only.
- MCP: the client answers the `roots` and `sampling` requests of a server when the server entry permits them. `roots` is on by default for a stdio server and off for a URL server. `sampling` is off by default, and the model runs only after you permit the request.
- MCP: the sign-in sends the URL of a Client ID Metadata Document as the client identifier when the authorization server reads such documents. `auth.client_metadata_url` sets another document, and `false` selects registration. The Vis document is at `/oauth/mcp-client.json` of the Vis site.
- MCP: `auth.client_name` sets the name that the OAuth registration sends for one server. The default name is `Claude Code`.
- MCP: a block calls a tool of a server by the name of the server, for example `await linear.get_issue(id="ENG-1")`. `inspect.signature(linear.get_issue)` gives the parameters of the tool, and `apropos` and `doc` find each server, tool and prompt. A server whose name Python or Vis has gets the prefix `mcp_`: the server `time` is `mcp_time`.
- MCP: the resources of each connected server are attachments with the id `mcp:<server>:<uri>`. `list_attachments`, `get_attachment`, `read_attachment` and `show_attachment` take that id, the URI or the name.
- Extensions: `vis.tools.linear.get_issue(id="ENG-1")` runs an MCP tool from an extension, with keyword arguments or one dict. `vis.tools.linear()` lists the tools of the server.
- Hooks: an op hook can name a pattern. `*` matches any characters, so `gh.*` matches each tool of `gh`. A hook names an MCP tool by its server, such as `linear.get_issue` or `linear.*`.
- Gateway: `summary=true` on the live view lists and on `GET /v1/apps` gives each app without its body. On an event stream, `app_patches=elided` sends a large patch of an app without the patch, and `app_opens=summary` sends the `view.open` of a large app without its body. A read of one app takes `since` and answers `patches`: the changes after that seq, with a long string as edits of the string that the client holds. A client that sends none of these options gets the same data as before.
- Gateway: a request can have a gzip body (`Content-Encoding: gzip`). Each answer has the header `Accept-Encoding: gzip`, so a client knows that it can compress a body.
- Python SDK: `GatewayClient` asks a gateway on another machine for gzip answers, and compresses a JSON body of 1024 bytes or more when the gateway announces gzip. Event streams stay plain, and a gateway on the same machine gets no compression.
- Companion: on a phone, a second tap on a box of a one-time code opens the paste menu of the system at that box. The app reads no pasteboard, so iOS asks for no permission.
- Export: the HTML export has the conversation of each subagent. A click on a subagent row opens it, and a Back button returns to the parent session.
- Examples: in `examples/durable-lambda/`, each session that a person starts and each workflow run that makes its own session gets its own worker. A run does not wait for another run and does not slow the sessions of people.

### Changed
- MCP: the sandbox names `mcp` and `mcp_call` are removed, and `vis.tools.mcp_call` is not a tool. Call a tool by the name of its server. The session context has one row for each server, with `python_name`, `scope`, `transport` and `status`, and no tool names.
- Tools: a tool list (`--tools`, the allow list and the deny list) names an MCP tool by its server, as an op hook does. `-linear.*` turns off the tools of one server. A list refuses `mcp_call` and tells the right name. A saved list that denies `mcp_call` still turns off each MCP tool.
- Hooks: `mcp/call` and `mcp_call` are not hook names. A hook that names one of them runs for no call, and `vis doctor` tells you.
- Gateway: the answers of `PUT`, `PATCH` and `DELETE` are compressed on request, as the answers of `GET` and `POST` are. Only text is compressed. Audio, video, images, a snapshot and an answer to a byte range go as they are, with their length. A text file has no byte ranges.
- TUI, Companion: an app body travels only when the app shows, and a change of a large app travels as edits. With a 898 kB diff in an app, 40 changes on one stream of the TUI took 8 kB, not 37 MB.
- Review: **This session** shows only your own files that differ from the base branch. The switch **Include merged changes** shows the full list. The header shows the base as the branch and a short commit, for example `main@ed2ab45f`.
- Companion: a long transcript scrolls without stops, and a large diff opens with fewer lines on a phone.

### Fixed
- Council: after a provider rate limit (429) fails a turn of your session, Council holds the notifications for that session for 60 seconds. Then one turn gets all of them. Each rate limit in a row doubles that time, to 15 minutes at most. A turn that you start gets the held notifications at once. Before, each subagent result started one more turn immediately, so the same provider error showed one time for each subagent. A subagent still takes a follow-up task from its parent during that time.
- Sandbox: a `next(...)` call that finds no item at the top level of a block fails with `StopIteration`, and the error shows the line of the call. Before, the error was `RuntimeError: coroutine raised StopIteration` and showed no line. The Python runtime is now at commit cea960d.
- Gateway: a cached list is fetched one time when two readers find it old at the same moment. Before, the later reader could start a second fetch.
- Gateway: a client that connects while another Vis process runs a turn gets each event of that turn one time. Before, the start of the turn could arrive two times.
- TUI: wheel ticks in the opposite direction at the end of a scroll do not make the direction lock weaker. Before, each such tick decreased the lock, and a later tick could move the view back.
- TUI: a reply of the terminal that arrives in parts, or without its end, is never typed into the input. Before, a slow connection could put text such as `]11;rgb:0000/0000/0000` in the composer.
- TUI: a dialog or a `C-x` band that opens right after the input changes opens over the newest frame. Before, rows of the slash menu could stay around the Settings dialog that `/settings` opened, until the dialog closed.
- TUI: when `SIGTERM` stops the TUI, the terminal gets its default background color again. Before, the background color of the theme stayed in the terminal.
- Examples: in `examples/durable-lambda/`, a change of a workflow file on `main` of the repository comes to the stack. Before, only Save in the editor wrote a workflow, so the stack did not get an edit made in GitHub. Save refuses a source that is older than the file of the repository.
- Gateway: a gzip body can inflate to 64 MiB at most; a larger body gets status 413. Before, a 2 MB body could make the gateway allocate 2 GB. A body that is not gzip, or a gzip body that ends early, gets status 400. Before, the first got status 500 and the second was read as a shorter body. A body with a coding that the gateway does not read (`br`, `deflate`) gets status 415. Before, the handler got the compressed bytes: an attachment was stored as those bytes.
- Gateway: `/docs` obeys `Accept-Encoding: gzip;q=0` and sends `Vary: Accept-Encoding` one time.
- Gateway: a frame keeps a `set` of a node after the group of the node is dropped and added again in the same frame. Before, a client that applied the frame showed the older value until the next change.
- Gateway: a read with `since` answers the whole app after a new owner changes the icon of the app. Before, it answered no change, and the client kept the old icon.
- Python SDK: `view.batch()` keeps a `set` of a node after the group of the node is dropped and added again in the batch. Before, the app kept the value of the added group.
- Python SDK: `view.node(id)` finds a diff that has a toolbar. Before, it raised `KeyError`.
- TUI: a global app that changed and closed while the connection was away leaves the app list. Before, it stayed in the list as a live app.
- MCP: a stdio server that exits on a request before `initialize` connects. A Streamable HTTP server that refuses the first request with status 406, 415 or 422 connects.
- MCP: a question of a server on a shared connection goes only to the session that waits for it. Before, it could show in another session.
- MCP: a deny entry such as `linear.get-issue` turns off the tool `linear.get_issue`.
- MCP: a saved token with no expiry time counts as valid. Before, the client read it as expired.
- MCP: the client sends the registered client secret at the token exchange and at each refresh. Before, the sign-in to such a server failed after the approval. When a server asks for one more scope, the client asks for the earlier scope and the new scope together.
- Review: **This session** keeps your own new file when another session works in the same folder at the same time. A new diff stays above the notice.
- Council: a subagent turn that its leader stops names the leader. Before, the turn said `Cancelled by user.`
- Markdown: one `~` is text. Before, the text between two `~/` paths showed struck through. Only `~~text~~` is strikethrough.
- CLI: `--debug`, `--verbose` and `-v` work before or after each command, also with `tui` and `desktop`. Before, `vis-agent tui --debug` stopped with exit 2, and `vis-agent --debug tui` ran an agent with the prompt `tui`.
- TUI, Companion: the team table has a rule under the row of the leader.
- Companion: a tap on a session while a share arrives keeps that session open.
- Companion: a bare URL in an answer ends before a quote. Before, the link in `{"url": "https://a.example/x"}` took the quote and the brace.
- Companion: the **Add comment** control of a diff does not cover the line number or the code. The icon of an app is in the middle of a dialog band.
- Examples: in `examples/durable-lambda/`, the settings of a run session open, an archived run session is not in the list of active sessions, an open tab of Vis web keeps no worker, and a session that got no turn is removed after 1 day.

## [v0.5.19] - 2026-11-16

### Added
- Gateway: a machine can have a name. Set the environment variable `VIS_MACHINE_NAME` or the key `machine_name` in the global configuration, or change **Machine name** in Settings → General. The variable wins over the saved name. The gateway reports the name as `machine_name` in `GET /healthz`, `GET /readyz`, the admin status and the web launch grant.
- Companion: a machine shows the name that its gateway reports, not the host of its address. A name that you give the machine with **Rename** on your device wins.
- Python SDK: `machine_name()` and `set_machine_name(name)` read and save the machine name.
- Gateway: the agent can have one fixed name. Set the environment variable `VIS_AGENT_NAME`, or lock the saved name with `agent_name_locked: true` in the global configuration. No project changes a fixed name. A settings write for `agent_name` takes `is_locked` to save the name with or without the lock. The gateway answers the rename of a fixed name with 409 and the error type `setting-locked`, and the setting row has `lock_reason`.
- Python SDK: `agent_name()` reads the agent name, and `set_agent_name(name, locked=)` saves it, with or without the lock.
- TUI, Companion: a fixed agent name shows as **(locked)** with the reason, and you cannot edit it.
- Web app: a white label. A brand gives the web app a name, a logo, a link for the logo, icon links in the header and one theme. With a brand theme, Preferences shows no theme choice. See **White label** in the manual.
- Gateway: `GET /v1/web/brand` answers the brand of the web app, and `PUT` and `DELETE` on the same route save and remove it. The gateway keeps the brand in `gateway/web-brand.json` in the Vis home.
- Python SDK: `web_brand()`, `set_web_brand(name=, logo=, href=, links=, theme=)` and `clear_web_brand()` read, save and remove the brand of the web app.
- Companion: `VIS_WEB_BRAND=<file>` gives `npm run build:web` a brand from a JSON file. A brand that breaks a rule stops the build.
- TUI: **Ctrl+X s e** exports the open session. A menu asks for the format: HTML, Markdown or a snapshot. Vis saves the file in **Vis Artifacts** in your downloads folder. In the session switcher, **Ctrl+X** exports the selected session, and in **Projects**, **e** exports the session of a row.
- TUI: a notification can have links. The export notification shows the folder and the file name, and a click on one opens the folder in the file manager.
- Companion: in the desktop app, the path in the export notification is a link. A click on it shows the file in the file manager again.
- Companion: the actions of a session in the session list, and the menu of the session header, have **Export** with three formats: HTML, Markdown and Snapshot (`.vissnap`). The web app downloads the file, the desktop app saves it in **Vis Artifacts** and shows it in the file manager, and the phone app opens the share sheet. A desktop app or a browser that can share a file asks you to keep the file or to share it. **Ctrl+X s e** and the command palette open the same menu.
- Companion: **Import snapshot…** in the actions of **Sessions** in a project imports a `.vissnap` file as a new session and opens it. The same action in the actions of a group puts the new session in that group. **Ctrl+X s i** and the command palette import into the project and the group of the open session.
- TUI: **Ctrl+X s i** imports a `.vissnap` file as a new session and opens it. You type the path of the file. If the project has groups, a list asks for its sessions or one group. In **Projects**, **i** imports into the project or the group of the row.
- Examples: in `examples/durable-lambda/`, each session works in its own clone of the repository, and S3 keeps a copy of that work. A new worker or a new file system gets the work back. A session can put its work on the newest release (resync), a workflow run can work in a session that a person selects, and a delete of a session removes its work.
- Examples: in `examples/durable-lambda/`, a workflow can wait for the decision of a person. `ctx.gate(key, title, about=, document=)` stops the run and returns a `Decision` with `approved` and `comment`. A person decides on the Workflows page, on the Factory page, in the new Gates tab of the Workflows app, or with `POST /dashboard/api/runs/<id>/gates/<key>`. A run that waits has no process.
- Examples: in `examples/durable-lambda/`, the image holds the Parakeet speech-to-text model, so Vis web takes dictation on AWS Lambda. `DURABLE_MACHINE_NAME` of `deploy.sh` gives the stack its machine name.
- Examples: the README of `examples/durable-lambda/` has a Performance section with the measured size of the image, the cold start of each function, the start of a worker, the memory in use and the time of the runs.
- Apps: choose one of 32 icons with `vis.ui.app(..., icon="review")`. The app menu and header show the icon in Companion and a text mark in the terminal. Review uses its own code review icon. Reopen an app by key to change its icon without replacing its state.
- Components: four new components for forms and live views. `vis.ui.badge` shows a row of short labels, `vis.ui.listing` shows a list with bullets or numbers, `vis.ui.chart` shows numbers as bars or lines, and `vis.ui.datetime` takes a date, a time or both as text in the form of its `mode`. The terminal and the Companion app draw each of them.
- Companion: `npm run storybook:contrast` takes `CONTRAST_THEMES` (a list of themes to check) and `CONTRAST_REPORT` (a file for all failures as JSON).
- Companion: the menu of the session header lists each session app by its name. A press opens the app, and a press on the open app closes it. Before, a grid button opened a dialog with the apps. The command `session-apps` and its key open that menu.
- Python SDK: session groups. `client.groups()` lists the groups, `client.group(name)` gets a group or makes it, and `client.create_group`, `client.update_group` and `client.delete_group` change them. `client.create_session(group=...)` makes a session in a group, and `Session.set_group` moves a session into a group or out of it. Each group is a typed `SessionGroup`.

### Changed
- Search: the search for a file by name is faster in large projects. In the fff benchmark it is 1.1 to 1.8 times faster with 10,000 files and up to 3 times faster with 100,000 files. A new scan of a project does not read the text files again that did not change. The speed of grep is the same. `com.blockether/fff` is at 0.12.21, which has the changes of upstream fff.
- Examples: in `examples/durable-lambda/`, the dashboard is at `/dashboard` with the workflows and the runs, the factory is at `/dashboard/factory` and Vis web with the sessions is at `/dashboard/vis`. `/` goes to the dashboard, and the API is below `/dashboard/api/`. The Sessions page and the Architecture page are removed: Vis web shows the sessions and the README has the architecture.
- Examples: the pages of `examples/durable-lambda/` fit a phone. The page links are in the top bar, an open order stays in the width of the screen, and a gate is above its long document.
- Examples: the example in `examples/durable-lambda/` has the name Software factory. The pages, the messages, the documents and the commits of a session use the name, and it is the default machine name of a stack. The directory, the package `durable`, the `DURABLE_*` variables and the stack name do not change.
- Examples: in `examples/durable-lambda/`, Save in the workflow editor commits the file `workflows/<name>.py` to `main` of the repository, and Delete removes it there. The button Add activity and the line of activity names below the editor are removed.
- Examples: the stations of the Factory page in `examples/durable-lambda/` are smaller. A phone shows them in rows of three, in the middle of the screen. A download is an icon, and the text of a file dialog stays in the width of a phone.
- Examples: `examples/durable-lambda/Dockerfile` names Vis by its commit (`VIS_COMMIT`) with the SHA-256 of the engine and of the web app, and the build stops when the engine reports another commit. The worker has 4096 MB.
- Apps: an app that is live shows no state word. The Companion and the TUI show a word only for an app that is disconnected, closed or archived. Before, the word **Live** stood next to the name of each app, in the app header and in the app lists.
- Examples: on the Factory page of `examples/durable-lambda/`, the box for the brief of a song is large, with larger text. Write the brief in the box, or give a `.md` or `.txt` file of at most 20 kB: the **Use a file** button or a drop on the card puts the text of the file in the box, and you can change it before you start the order.
- Examples: the `durable` package of `examples/durable-lambda/` has one module for each task. `settings.py`, `helpers.py` and `domain.py` have the shared rules, `git.py` and `worktree.py` have the repository, `app.py` has the routes, and the packages `dashboard/`, `vis/` and `workflows/` have the front function, the work with Vis and the workflows. The README lists each module.
- Examples: in `examples/durable-lambda/`, `durable/settings.py` is the one module that reads the environment and has each path, limit, time and name. The worker calls the Vis gateway with the Vis SDK and not with its own HTTP calls. Each function and class of the package has a docstring.
- Examples: `examples/durable-lambda/` has three workflows: `song_factory`, `studio_review` and `remix_and_publish`. `song_factory` starts from a prompt. It writes the song sheet, waits for its approval, records the song as code, waits for the approval of the song and then pushes it to GitHub. The README is short, and `docs/reference.md` and `docs/security.md` have the details. A stack that has workflows in S3 keeps them: on the Workflows page, save the new `song_factory` and delete the removed workflows.
- Performance: with an open digest, the TUI renders the steps of a long turn on a pool of threads. The first frame of a turn with 111 steps takes 22 ms instead of 150-225 ms. A computer with fewer than three processors uses one thread, as before.
- Performance: while a turn runs with an open digest, the TUI builds only the rows that changed. A frame takes 1.2-1.7 ms instead of 16 ms, and a frame with a new step takes 7-9 ms instead of 35-46 ms.
- Performance: the TUI uses Lanterna 3.1.5-vis.61. A width measure of 14 799 transcript rows takes 14 ms instead of 97 ms.
- Performance: after a change of the terminal width or a toggle of all digests, the TUI calculates the heights of a long session from the step output and does not copy it. In a session with 320 messages and 47 MB of output, that frame takes 30-80 ms instead of 205-390 ms.
- Performance: in a terminal with the Kitty graphics protocol, the TUI prepares a new picture on a worker thread and not in the frame that shows it. The box of the picture is empty for a short time, typically 2-30 ms, and then the picture shows. A scroll frame does not wait for a picture; before, one large picture held a frame for more than 100 ms. The picture also shows while a turn runs or the pointer is on the header. A file that gives no picture is read one time, not in each frame. A modal and the C-x band prepare their pictures at once, as before.
- Performance: an open digest lays out the Result of a step only when its Code is open, and keeps the rows of a large Result. In a turn where one step has 1.4 MB of output, the frame after a press on the digest or on a disclosure in that turn takes 20-30 ms instead of 770-870 ms.
- Performance: the first layout of a large Result is faster. The TUI makes the Markdown tree of a text one time, not two times, and it justifies the lines without regular expressions. In a turn where one step has 1.4 MB of output, the first open of the Code takes 250-360 ms instead of 430-520 ms, and a new terminal width takes 300-320 ms instead of 420-450 ms.
- Performance: a press on a disclosure does not calculate the unchanged steps of the turn again. The TUI keeps the coloured code rows, the thinking rows and the display blocks of each step, and the rows of 300 000 Result lines. After "expand all", the first press in a turn with 1.4 MB of output takes 50-60 ms instead of 450-500 ms, and in other large turns it takes 19-27 ms. In a session with 320 messages, the background calculation of all heights after "expand all" takes 2.6 s instead of 4-7 s.
- Performance: a copy of transcript text removes the invisible row marks with one table read for each character. The clean of 40 000 copied rows takes 77 ms instead of 543 ms.
- TUI: the TUI uses Lanterna 3.1.5-vis.62. Lanterna owns the inline style marks of a line: their range, their painted cells and their carry across a wrap. The TUI has one namespace for the row markers and one for text with ANSI colours.

### Removed
- Sessions: the `/export` slash command is gone. Use **Ctrl+X s e** in the TUI, **Export** in the Companion session actions, or `vis-agent sessions export`.
- Examples: `examples/durable-lambda/` has no password and no sign-in page. Each person who has the address of the stack can use it. The parameter `/<stack>/password`, `POST /login` and `POST /logout` are gone.
- Examples: in `examples/durable-lambda/`, `ctx.receive`, the addresses `runs/<id>/inputs/<key>` and the drop zone of the pages are gone. Use `ctx.gate`. The workflows `brief_to_arrangement`, `commission_intake` and `mix_triage` and the script `decide.py` are gone.
- Examples: the `examples/live-apps/` and `examples/aws-lambda/` directories are gone. `examples/durable-lambda/` is the example that runs Vis on AWS Lambda.
- Drafts: Vis has no draft workspaces. The tools `draft_create`, `draft_status`, `draft_diff`, `draft_sync`, `draft_approve` and `draft_discard`, the setting `draft_backend`, the `draft` key of a `workspace.filesystem` entry and the two manual pages are gone. A session always works in its own directory, as it did with the default `draft_backend: off`.
- Drafts: Vis does not ship the Rift library and makes no Git worktree for a session. The operation names `draft/create`, `draft/sync`, `draft/approve`, `draft/discard` and `git/commit` are gone, so a hook on one of them matches no operation.
- Drafts: the workspace of a session has only `root` and `label` in a session row, and `id`, `root`, `agent_name`, `label` and `git` in the workspace answer. The keys `repo_root`, `fork_ms`, `is_draft`, `draft`, `backend`, `branch`, `ahead`, `pending`, `repositories`, `draft_changes`, `working_changes`, `draft_error` and `recovery_required` are gone.
- Drafts: at the first start that does not share the store with another Vis process, Vis moves each session of a draft back to the directory that the draft came from and removes the draft columns from its store. Vis does not delete the draft directories in `~/.vis/drafts` or the `vis/<label>` branches. Approve or copy unfinished draft work before you update.
- Drafts: Vis ignores a `draft` key that an older version stored in the machine settings, in the project settings of `.vis/config.yml` or in the settings of a group or a session. The next save of those settings removes the key. In a `vis.yml` or `~/.vis/config.yml` that a person writes, Vis reports the key by name and does not apply the access settings of that file. Remove the key there.

### Fixed
- Examples: Vis web on a stack of `examples/durable-lambda/` shows a text file of a session again. The content security policy of the page did not permit the app to read a downloaded file, so the file dialog said `This artifact could not be read.`
- Examples: the icons on the pages of `examples/durable-lambda/` do not flicker. Before, each click and each refresh made the page parts again, also when their data was the same. Now a part changes only when its data changes, and a duration counts in place.
- Examples: the Workflows page of `examples/durable-lambda/` shows the text of a note of a run. Before, it showed `[object Object]`.
- Examples: on a phone, the tabs of the Workflows page of `examples/durable-lambda/` have space above them and at the two sides. Before, they touched the line of the top bar.
- Review: the Review app tells in its notice which files are too large to show and how many findings have no thread. Before, this text was the label of the diff, thus the Companion showed a long line of file names as a heading above the toolbar.
- Companion: when the program of an app connects again, the app header does not show **Disconnected** from the old refusal. Before, the word stayed until the next action.
- Companion: a long review opens without a stop of the page. A diff mounts the lines of a file only when the file comes near the visible area, and it removes them when the file goes far away. Before, a review of 19,000 lines in 165 files mounted all lines at the same time, and the page did not respond for more than a second. Find in diff and the file tree show a file that is not mounted yet.
- Companion: a tab of an app shows that it is selected immediately after a press. Before, the tab changed only when the answer of the app owner came, thus the tabs of an app with a slow owner or a slow connection looked slow. If the owner does not change the selection in 3 seconds, the tab of the owner shows again.
- grep: the gateway no longer stops when a program makes a file shorter while Vis has it in the search index. Before, the next search read past the new end of the file, the system ended the gateway with a bus error and each open session lost its connection. The correction is in `com.blockether/fff` 0.12.20.
- Companion: on Android, the Back button closes an open menu and does not leave the app. A tap that opens a menu of the session header or of a project does not close it at once.
- Companion: a file that the phone app shares keeps its file name. Before, the name started with a number.
- Companion: the phone app removes the files that it kept for a share after one day. Before, the file of a completed share stayed in the cache of the app.
- Companion: in the session list, **Esc** closes an open menu of a project, of its groups or of its sessions. Before, only a press outside the menu closed it.
- Companion: when the actions of a session row are open, a tap outside the row closes them and does nothing else. Before, on iOS the actions stayed open.
- Companion: a second local build of the desktop app works. Before, `npm run package:desktop` stopped with "Failed to install desktop build tools" when the directory of the build tools came from an earlier build.
- TUI: a line with red error text keeps its last characters when it fills its column. Before, the TUI cut two characters, or one character and an ellipsis.
- TUI: red error text that wraps is red on each row. Before, only the first row was red.
- TUI: a padded line with bold, code, link or error text has its full width. Before, it was short by one column for each style mark.
- TUI: a copy of red error text has no invisible style marks.
- Terminal: signed bars share a zero marker. Long list details wrap. Narrow charts keep their values visible.
- TUI: after the commands that open or close all details, the TUI measures the turns again in its idle time, and the scrollbar shows the correct length. Before, the length stayed an estimate (20 151 rows for 8 655 in one session), and the thumb jumped during the scroll.
- Companion: on a phone, a narrow table column is as wide as its longest word and the table scrolls to the side. Before, a word such as "qualification" broke in the middle.
- Companion: counters fill each row. Before, three counters on a phone left one empty cell.
- Companion: the header of a session app has the height of the session header, so its close button is level with the header icons. Before, the button was 4 px higher.
- Companion: the toolbar of the Review app wraps on a narrow panel. Before, at a width of 820 px the scope selector showed only a part of its text.
- Themes: the text of the memory overlay, of "No changes" in a diff, of iteration headers and of blocked links has a contrast of 4.5:1 or more in each theme. The edge of an input field has a contrast of 3:1 or more. Before, the lowest values were 1.6:1 for text and 1.13:1 for a field edge.
- Themes: in the high-contrast and paper themes, the empty part of a progress bar is a thin line, the series of a bar chart have different patterns, and a disabled control keeps its full colour with a dashed edge. Before, a partly full bar looked full, and disabled text had a contrast of 3.36:1.
- Providers: price a fallback response with the rates of the model that answered. A refusal that contains text or a partial tool call now stays a refusal, not a successful response. Anthropic sessions keep the refusal text in history but return no tool calls to execute. Needs svar 0.7.240.
- Providers: when a Claude 5 model declines a request (`stop_reason: refusal`), Anthropic serves the request on its fallback model in the same call. Vis asks for the default fallback of the provider on Anthropic and on the Anthropic coding plan, and keeps no model list. The turn note names the model that answered. The `refusal_fallback` setting turns this off. Before, Vis sent the request again to Claude Opus 4.8. The coding plan does not list that model, so the refusal stopped the turn. Needs svar 0.7.239.
- Companion: the Send bar of the Review app shows only when there is a saved draft, a send in progress or a receipt, and it has the same padding as the diff. Before, an empty Send button stayed at the left edge of the panel.
- Gateway: a session in a group lists in the project of that group. Before, the session list, the project overview and the event of a new session used the directory of the session, so the session showed in a different project than its group.
- Review: the Review app keeps its scope (range, file, full files, Git scope) and the results of the last checks and of the last AI review after a restart of Vis. It writes them to a state file next to its journal. Before, a restart showed the default scope and no results.
- Python CLI: with shared packages, the pip of a child process replaces and removes a package. Before, `pip uninstall` in a child process of `vis-agent python --shared` removed nothing, and an install of a different version left the files of the two versions. Vis now makes the shared packages directory itself the environment of that child process: it adds `pyvenv.cfg` and `lib` there, and `sys.executable` is `.python/python3`. A console script that pip installed there before this change starts the old environment: install its package again. (#481)
- TUI: after a change of a setting or of the theme, the first frame of a turn with a large open Result took 12-13 s. The TUI compared the full output text again for each row of the Result. It now compares that text one time, and the frame takes 230-280 ms for a Result of 1.4 MB.

## [v0.5.18] - 2026-11-14

### Added
- Python CLI: `vis-agent python --shared uv` supports `add`, `remove`, `lock`, `export`, `tree` and `pip install`, `pip uninstall`, `pip list`, `pip freeze` and `pip show`. Each command uses the embedded Python and the shared packages, and none creates `.venv`. `uv add` and `uv remove` change `pyproject.toml` and `uv.lock`, then install the lock into shared packages. A removed package stays there, because other projects can use it. `uv pip sync` stays unavailable, because it deletes the packages of other projects. Before, each command but `sync` stopped with an error.
- Python CLI: `vis-agent python --shared uv run COMMAND` runs a command in the embedded Python with the shared packages. No other Python starts and the command does not use `.venv`. The command is `python`, `pip`, a Python file, a module with `-m`, or a console script or program of a package in shared packages. In a uv project, the command first installs the locked dependencies into shared packages. `--no-sync` runs the command without the install. `--with`, `--python` and `--directory` are not available. Before, the command stopped with an error.
- Python SDK: `Session.attachments()` gives the files that the model attached: of the whole conversation, of one turn, of some turns, or of the last turn with `-1`. `Turn.attachments()` gives the files of that turn. Each `Attachment` has the turn ID, the file name, the version and the size; `read()` gives the bytes and `text()` the text. Each row of `GET /v1/sessions/:sid/artifacts` has a new field `turn_id`.

### Fixed
- Python CLI: a `-v`, `--verbose` or `--debug` after `vis-agent python` goes only to the Python program. Before, `vis-agent python -m pytest -v` also printed the debug logs of Vis.
- Python CLI: each word after the program of `vis-agent python` goes to the program. Before, Vis and its launcher read `--help`, `-h`, `--gateway`, `--measure`, `--jfr`, `--jvm` and `--stream-trace` there, so `vis-agent python script.py --help` printed the help of Vis. Put the options of Vis before the program.
- Python CLI: in a project, `vis-agent python -m pip install` installs into the environment of the project. Before, it wrote into the directory of the Python runtime.
- Python CLI: a child process that a program starts with `sys.executable` imports the packages of `vis-agent python`: the project environment, or the shared packages. A console script that pip installed there runs by itself. Before, the child process knew only the Python runtime. For shared packages, Vis keeps a small environment in the `.python` directory of the shared packages.
- Python CLI: `vis-agent python -- uv` and `vis-agent python --shared uv run --script uv` run a file with the name `uv`. Before, they started the bundled uv.
- Python CLI: `vis-agent python --shared -m pip install` installs into shared packages (`~/.vis/python/packages` or `VIS_PYTHON_PACKAGES`). The same applies to `vis-agent python -m pip` outside a project. Before, pip reported a success but wrote into the directory of the Python runtime, which a runtime update replaces. pip in `vis-agent python` does not install or uninstall pip, because the Python runtime owns it.
- Jail (#474): on macOS, a jailed command can start `vis-agent` with Python extensions. Each jailed child gets a private directory in `VIS_RUNTIME_DIR`, where it can bind Unix sockets and connect to them. The jail refuses a Unix socket bind in all other paths. The Python runtime makes the directory and deletes it after the child stops, without following symbolic links. A gateway start also deletes the directories that a killed Vis process left, under the task directory in its owner record. An invalid task directory no longer prevents a gateway from ending its confined processes. Before, each extension worker failed with "Operation not permitted" when it bound its control socket in `/tmp`. The Python runtime is now at commit 0e324e3.
- Extensions (#475): a reload that replaces a Python extension restarts each worker that ran the old code. These are the registration worker and the extension worker of each session that used the extension. The threads, timers and file locks of the old code end with that process. A worker with a running call restarts when the call ends. Before, the old code continued in the same process, so a background job kept its file lock and the new code could not take it.
- Automations (#476): a macOS sleep no longer fails a running turn. The turn watchdog removes the time that the host slept from the idle time. The start of a Python worker and svar 0.7.238 measure their time limits on a monotonic clock, which stops while the host sleeps. On macOS, the host stays awake while an automation run executes. A temporary run whose turn stopped before it reached the model runs one more time, in a new temporary session. The reason of each of the two runs names the other run. A retry is never retried. A cancelled run, a stall after the model, an extension automation and a run in a kept session do not retry. Before, the first watchdog check after the wake failed the turn with "Turn stalled before reaching the provider", and nothing ran it again.
- Gateway: `GET /v1/sessions/:sid/turns/:tid` answers for a turn that ended before the gateway restarted. Before, the route gave 404 `turn-not-found`, and `Turn.wait` of the Python SDK failed after a restart.
- Python SDK: `Turn.wait` continues when a proxy ends the event stream of a long turn. Before, the wait raised `TransportError` ("event reconnect budget exhausted") after four connections, while the turn continued.

## [v0.5.17] - 2026-11-13

### Added
- Context: Claude Opus 5.5, Claude Fable and Claude Sonnet have a soft context budget of 250k tokens. The input window of the route still caps it.

### Changed
- Sandbox: a directory walk that reaches the limit of 10,000 entries in one block returns what it found, and the block output shows one note that the result is partial. Before, the walk raised an error and lost every entry that it had found. The Python runtime is now 0.5.28.
- Sandbox: the agent has no `cat` and no `patch`. It reads and edits files with plain Python, and the core prompt shows how: print only the lines that you need, and assert that the old text occurs one time before you write. In an A/B test with GPT on the 12 benchmark tasks, the arm without the two tools passed 7 tasks and the arm with them passed 5, at 3% less cost. Vis no longer depends on `java-diff-utils`.
- Sandbox: a printed result shows up to 8192 estimated tokens before Vis clips it. Before, the limit was 4096.
- Goals: the goal rules are a short decision list: complete the goal, continue with tools, or set `blocked` in the iteration that finds no authorized action. Before, the model waited for 3 continuations before it set `blocked`. A fold no longer removes the goal objective from the model input.
- Providers: the model lists show a preview that is newer than the current model of its line, such as `qwen4-max-preview`, and hide a model that a current model replaces, such as `glm-5.2`. This comes from svar 0.7.235.
- Extensions: vis-spel 0.1.29 puts the browser workflow in the extension prompt.

### Fixed
- Python (#465): a turn cancel no longer stops the Python worker of the session. Before, each later call failed with "worker was retired (exited unexpectedly)". A cancel also no longer cancels the context hooks of the extensions.
- Python (#472): the next turn makes a new environment for a session whose trusted-extension worker is dead or holds its GIL. A hung worker holds the next turn for 5 seconds at most.
- Jail (#469, #470): on macOS, a jailed command can stop its own children and connect to a server that the same jail started. Each front door has one owner session for the life of the gateway, so a process that leaves its worker cannot use the rules of a different session. A gateway start and a gateway stop end the jailed processes that ended runs left. On macOS, this includes detached processes.
- Jail (#473): a jailed child of another Vis process cannot connect to the gateway API or to a front door on loopback.
- Jail (#471): on Linux with kernel 6.12 or later (Landlock ABI 6), a jailed command can send signals only to the processes that it started. On an older kernel, the gateway log shows a warning when it starts.
- Sandbox (#467): the memory gate follows physical memory: a third of it, at least 5120 MB and at most three quarters. Before, a fixed budget of 3072 MB stopped idle sandboxes before their idle time ended. On Linux, an LXC guest uses its own memory limit.
- Activity (#468): a live snapshot reads Activity pages outside the write lock, so it does not wait for the writes of all sessions.
- Docs (#466): `apropos` also finds a tool by the start of its row, for example an extension tool by its description.
- Goals: a new goal objective and a one-shot session keep the provider prompt cache.
- Configuration: a session that starts with `--no-global` uses its saved configuration tiers on every thread. Before, a resumed turn could read the global tier and lose the prompt cache.
- Companion: the provider summary shows the GitHub Copilot premium request quota. Before, it showed only the unlimited chat and completions windows.
- Companion: in the live view dialog, Interrupt is on the left, under a leading status line or progress bar.
- TUI and Companion: the leader row shows its wait after its time, such as `22m 05s (waited 8m 52s)`.
- Sessions: the session list and the search order use the end of the newest agent reply. Before, a sent message moved the session to the top before an agent replied. Three new indexes make this order about two times faster: on a store with 3,117 sessions, from 135 ms to 60 ms.

### Package
- sqlite-jdbc 3.54.1.0 bundles SQLite 3.54.1, which fixes 11 SQLite CVEs.

## [v0.5.15] - 2026-11-11

### Added
- CLI: `vis-agent uninstall` removes Vis. It stops the gateway and the desktop app. Then it removes the command and its runtime, the desktop app copies and their data, the installer `PATH` line and `~/.vis`. `--keep-data` keeps the data, and `--dry-run` changes nothing. A run without a terminal needs `--yes`.
- Providers: GitHub Copilot has the model `claude-fable-5.2`, with plan pricing and a 1M input and 128K output limit. This comes from svar 0.7.234.

### Fixed
- Providers (#463): after a token refresh, the router no longer loses the model facts that a provider extension adds. Before, Claude then went to `/responses` with a small default output budget.
- Loop (#464): the recovery iteration sends the larger output budget that svar names. The final error shows the used tokens and the sent budget. This comes from svar 0.7.233.
- CLI: `vis-agent speech say hello world` speaks all the words, and `vis-agent sessions search foo bar` searches for all the words. Before, each used only the first word.
- CLI: each command refuses a flag that it does not declare and a word after its arguments, with exit status 2. A parent command refuses a word that is not a subcommand: `vis-agent extension bogus` exits 2 and does not show the help with exit status 0. `gateway mcp auth-logout` refuses a server that is not configured and has no saved tokens.
- CLI: a refusal prints one sentence with exit status 2, not a fatal error with Java class names. This applies to extension package refusals, gateway 4xx answers, speech errors, missing audio files, bad whole-number flags and MCP flag errors.
- Housekeeping: a short command that stopped during a cleanup walk no longer stops every walk of that folder for one day. On one computer, the bytecode store grew to 42 GB. A walk now holds a 10-minute lease, and only a finished walk stamps the full interval.
- Python extensions: when `uv` reaches its timeout, Vis stops the full process tree, also a child that `uv` starts during the stop. The installer error keeps the last partial output line, also when a detached child holds the output pipe on Linux.
- Companion: a session row that you drop on a group or on the Sessions area just after the drop mark shows goes to that place. Before, a fast release on a touch screen sometimes did nothing.

### Documentation
- Gateway service: the systemd example has `SuccessExitStatus=143`. On SIGTERM, the gateway exits with status 143, and without this line each `systemctl stop` or `restart` marked the service as failed. "Removing Vis" tells you to remove a gateway service unit that you set up yourself.

## [v0.5.14] - 2026-11-11

### Fixed
- One-shot runs: `vis-agent --persist --trajectory` again includes each Council child of the session and its cost. Since v0.2.38 the run wrote `the trajectory has no Council children: Unknown subagent operation list` and left out all children.
- Provider errors: when a streaming provider rejects a request, the error block shows the message of the provider, such as `The 'gpt-5.5' model is not supported when using Codex with a ChatGPT account.` Before, it said only that the provider rejected the request as invalid.
- Providers: an Anthropic or Gemini provider with no API key no longer fails with the error message `value`. The request goes out without a key header, and the provider answers with its own error, such as `x-api-key header is required`. This comes from svar 0.7.232.
- Sandbox: when Vis clips a long result, the hint names `read_session()` only while the `introspection` toggle is on. With the toggle off (the default), the hint says to slice or filter the result. Before, it always named `read_session()`, and the call failed with `NameError`.

### Changed
- One-shot runs: a `vis-agent -- "task"` run gets session introspection when the `introspection` toggle is on, as other sessions do. Then the run can read the full saved output of a clipped result. This undoes the v0.5.10 change. The `stdout-*` end-to-end tasks turn the toggle on in their `vis.yml`.

## [v0.5.13] - 2026-11-11

### Fixed
- Release: the `vis-agent` archives no longer ship Python bytecode. The build ran `pip` in the bundled interpreter, and `pip` wrote 675 `.pyc` files beside the standard library and the SDK packages (12.8 MB in the Linux x64 archive). The runtime keeps bytecode in a cache folder of each user, so it never read these files.

## [v0.5.12] - 2026-11-11

### Changed
- Python runtime: the runtime now owns source-module creation and cleanup, compilation caches and snapshot helpers. Vis supplies extension policy and host calls instead of a second module lifecycle. Closing a session during a module load no longer leaves that module registered. Code caches keep separate entries for normal, `-O` and `-OO` execution. Extension tracebacks now name the source file instead of `<string>`.
- Extensions (#462): `vis.tools` now uses the sandbox result types for text, lists and search pages. `next(page)`, `page.pages()` and `page.all()` fetch further search results through the host, even when the extension defines its own `grep`. Text results support `.get()` and `.keys()`. `vis.read_session` and `vis.list_sessions` use the sandbox result types and field hints. A session read includes `op` and prints its summary. Shell and Council results use the same presentation as the sandbox. Exact type checks and printed representations can change; JSON text and list shapes stay the same. The internal session host methods now return data, not JSON strings.
- Prompt: the REPRODUCE and CHECK states have one sentence each. REPRODUCE says: reproduce the reported bug before you edit. CHECK says: run the affected tests and compare the result with the task. A benchmark run with the longer rules gave no fewer reasoning tokens and no more passed tasks. The core prompt has 4,835 characters, not 5,817.
- Extensions: the shell handle of `vis.shell` and `vis.jailed_shell` takes the calls of the sandbox handle. The second positional argument of `sh.logs` is now `lines`, not `limit`: `sh.logs(0, 10)` reads 10 lines from the start. `sh.logs` takes `lines` and `limit` and the names `n`, `tail`, `start` and `bytes`, and `sh.wait` takes `secs` and `timeout`. A log page continues with `next(page)` and `page.pages()`. It answers 20 string methods of its text, such as `page.splitlines()` and `page.strip()`; another name, such as `page.title()`, raises `AttributeError`. It is a dictionary and not a `str`: `len(page)` counts its keys, and `in` tests a key. A field also answers as an attribute, such as `sh.exit`, when no dictionary method has its name. Read the `keys` field with `sh["keys"]`. A wrong key or attribute names the fields of the result. Outside Vis, a log read has the line rules of the engine: it keeps the newline of the last line, and it answers the `offset` and `is_eof` of its window.
- Extensions: `vis.shell("npm test", cwd="app")` and `vis.jailed_shell` take a command with keyword options, like `shell` in `python_execution`. The options map still works.
- SDK outside Vis: for the calls of the contract fixture `shell-handle.json` in `packages/vis-contract`, the shell handle gives the answers of the engine. The engine tests and the SDK tests run its 108 cases. The start answer has an empty `out`. `timed_out` and `timeout_secs` describe a wait. `stop` gives the status `stopped` and the exit code 143, and a second `stop` is refused. Outside Vis, the start answer has the status `running` and no exit code, also for a command that ends at once; before, such a command showed `exited`. In Vis, the start answer of such a command can show `exited`. A start with the `id` of a shell that runs answers that shell with `already_running` and starts no second process. Before, outside Vis a second process started and the handle of the first one stopped nothing. The same `id` with another command or another `cwd` is refused. An unknown id, a second `stop`, `type` after the exit, a missing `cwd`, a file as `cwd`, a `cmd` option that is not blank and a raw `send` of text that is not a string are refused with the words of the engine. A blank option counts as no option, a number as `cwd` counts as its text, and a value of `env` can be a number or a boolean. The `offset` of a `wait` answer is the offset that you gave, also after the end of the log. The start option `timeout_secs` no longer stops a process, as in the engine; `stop` and the exit of the host end it. Differences that stay: a child has pipes and not a terminal, it runs with `/bin/sh`, `vis.jailed_shell` is refused, a value of `env` cannot be a source map, and Ctrl-D does not end the input. No session holds the shell, so `attach` and `keys` are empty and `note` names a local process. The fixture names each difference that its calls show; the manual lists the others.
- Sandbox and extensions: the hint of a wrong attribute of a result shows a field that the dot can read (`vis-python-runtime` `b9b4c96`). The private SDK names `_ACTIVITY_PRESENTERS`, `_INPUT_TYPES` and `_RECEIPT_STAGES` are removed: the contract schemas own these lists.
- SDK: the Activity bounds and names, the tool tags, the provider vocabularies, the log tones and the goal bounds now come from the `vis-contract` schemas. An error for a bound or a name shows the schema value, and the handle id error names the character bound and the byte bound. `Session.goal` refuses an objective or a budget outside the bounds before it sends the request. An extension that declares an `Activity` with a label, or a tool tag other than `observation`, reads one schema when it loads.
- Attachments: the sandbox `attach` and `vis.attach` of an extension name the media type with one rule of the engine. The order is: the bytes, then the filename, then `application/x-ndjson` for two or more lines of JSON objects, then `text/plain` for UTF-8 text, then `application/octet-stream`. For ZIP bytes, only the filename of a ZIP-based format, such as `.xlsx`, `.docx` or `.epub`, replaces `application/zip`. An audio or video signature names the type only when the bytes hold a binary control character: plain text holds none, and a recording holds many. A bare MPEG or AAC frame header names audio only when a second frame also follows it at the frame length. Thus the bytes of text do not name audio or video, also text in an 8-bit encoding such as Windows-1251. An audio or video filename still names its type. Text that holds a control character, such as a DOS file that ends with the byte `0x1A`, can still read as audio. A recording without a tag keeps its type with a text filename. A file has the same type when it is stored and when it is kept as a reference. In an extension, text without a filename type is now `text/plain`, also one line of JSON. In the sandbox, a `.jsonl` or `.ndjson` filename and two or more lines of JSON objects are `application/x-ndjson`. Such a file is for the user, as a CSV file is: its audience is `user`, also when you give `audience='model'`. In the sandbox, text that holds a NUL byte and has no filename type is `application/octet-stream`. Bytes that have only the first bytes of a PNG file or of an MPEG audio frame, without a valid header, no longer take that type. An MPEG Layer I frame without a filename type is `application/octet-stream`. For a document with `audience='model'`, `attach` raises `VisToolError`, not `ValueError`. An HTML page that holds an inline `<svg>` is `text/html`, not `image/svg+xml`, and an `.xhtml` page is a document.
- Extensions: `vis.attach`, `vis.list_attachments`, `vis.get_attachment`, `vis.read_attachment` and `vis.show_attachment` run the same front code as the `python_execution` functions. `vis.attach` takes `kind`, `media_type`, `label` and `audience` by position after `filename`, and it accepts the keyword aliases of the sandbox, such as `name=` and `title=`. An error message that named `vis.attach:` now names `attach:`. In Vis, an empty payload raises `VisToolError`, not `ValueError`. In an extension and outside Vis, a CMYK or mode `1` image with a `.jpg` filename is now converted to RGB, as in the sandbox. Outside Vis there is no size limit and no reference: the functions read each file whole. Outside Vis, a refusal of the store is now a `RuntimeError`, not a `ValueError` or a `LookupError`, with the words of Vis for the calls of the contract fixture. There, a number as `media_type` or `kind` is stored as its text and `True` as `true`, `False` and blank text count as no value, and an `id` is a UUID with hyphens. The contract fixture `attachment-verbs.json` holds 79 calls, each with the whole answer of the engine. The engine tests and the SDK tests run it. Each call of the fixture that the host outside Vis answers differently names that difference: 26 calls do. Outside Vis, no rule gives the kind `doc` or keeps a document for the user only, and the bytes do not name the media type. The fixture has no call for the size limit, a reference, a file, an image or a figure: other tests of each door hold these.
- Sandbox and extensions: the `version` of a read function is a whole number of each numeric type, or its text. Thus `1`, `True`, `1.0`, `Decimal(1)` and `'1'` mean version 1. A value that is not whole, such as `1.5` or `'first'`, raises `ValueError: <verb>: version must be an integer, got <value>`. A type that `int` refuses, such as a list, raises `TypeError` with the same text. Before, the sandbox read `1.5` as `1`, and an extension raised `TypeError` for `'x'`, `1.5` and `''`. In the sandbox, a reference to a file for the model raises `VisToolError`, not `ValueError`. `attach` names the keyword `on_event`, which only an extension can use.
- Sandbox: `page.pages()` and `page.get(...)` of an `ls` page are those of a `grep` page. `page.pages(0)`, `page.pages(None)` and a negative bound give one page or the default bound, not an empty list or a `TypeError`, and `page.get(...)` answers `None`. `page.all()` still reads every page without a bound. Its answer is now plain text: it has no `next_offset`, no `is_capped` and no `next(...)`. `page.all(max_pages=N)` stops after N pages and says so.
- Sandbox and extensions (#462): a typed tool result is a read-only dictionary of its fields. `json.dumps(r)` also works with your own `default=`, and `isinstance(r, Mapping)` is true. `vis.tools` in an extension answers the same record as `python_execution`, and its `shell` answer is the same live handle. Three rules changed. Read a field that has the name of a dictionary method, such as `items`, as `r["items"]`. A record without a backing field iterates over its field names. A record is not hashable and is not a dataclass, and an assignment raises `AttributeError` or `TypeError`. The shell handle is the exception: `sh.exit = 9` sets an attribute that hides the field, and `sh["exit"]` keeps the value of the engine.

### Fixed
- Gateway: a running turn continues after a gateway restart and after a crash, with the same turn ID. Before, a crash of the gateway, such as `kill -9` or an out-of-memory stop, made the running turn interrupted. After a restart, a client that connected before the next gateway continued the turn saw the turn fail and start again, so the TUI showed the last message two times. The model gets a note that the turn continues in a new process. The transcript does not show the note. `turn.started` of a continued turn has `resumed: true`, and the Companion keeps the steps that it shows.
- Live views: a link that a patch appends without `target_kind` and with a target that has a scheme, such as `https:`, is a `url` link, as in a declared view. Before, the engine and the SDK refused the patch with `missing required property "target_kind"`, so `view["links"].add(id, label, url)` and `gh.watch` failed when a job failed. `gh.watch` also shows no link for a run that has no URL yet. Before, Vis showed its links node as an error card.
- Attachments: UTF-16 and UTF-32 text that starts with a byte-order mark is no longer `audio/mpeg`. An upload is an SVG image only when its root element is `<svg>`. Before, an HTML fragment or an XML file that holds `<svg` in another element was `image/svg+xml`; Vis now skips such a file. An upload that starts with `<!doctype html>` and has no `<html>` tag is `text/html`. Before, Vis skipped it.
- Sandbox: `attach` names MP4, M4A, FLAC, SVG and MP3 bytes by their content, and text that starts with `BM` is `text/plain`. Before, such text was `image/bmp`, and the media bytes were `text/plain` or `application/octet-stream` when the filename had no type.
- Extensions: `vis.attach` of a Pillow image with an alpha channel under a `.jpg` name stores a JPEG, as in the sandbox. Before, the image could not be written as JPEG.
- Extensions: `vis.attach` keeps a file above the attachment limit as a reference and does not copy it, as in the sandbox. The engine reads only the start of the file, to name its type. Before, it read the whole file and the engine refused it.
- Extensions: `vis.get_attachment(name, "1")` reads version 1, as in the sandbox. Before, it raised `TypeError`.
- Extensions: a module-level `_shell_wait`, `_shell_logs`, `_shell_type` or `_shell_stop` of an extension no longer replaces the transport of a `vis.tools` shell handle. Before, `sh.wait` of such a handle called the function of the extension.
- Extensions: an extension file runs in a module of its own. A module-level name of the extension, such as `__vis_typed_value__`, `_vis_json` or a function named `list`, no longer replaces a name of the runtime. Before, such a name changed each `vis.tools` answer, made each tool fail, or stopped the load. The globals of an extension no longer hold the names of the runtime.
- Extensions: `vis.tools` refuses an argument that holds itself with `ValueError: Circular reference detected`. Before, it raised `RecursionError`.
- Sandbox: a shell handle that a block still holds says that Shell commands are off when you call `sh.wait`, `sh.logs`, `sh.type` or `sh.stop` with the toggle off. Before, the call raised `KeyError: '__vis_process_surface__'`.
- Extensions (#427): a record that an extension passes to `vis.tools` keeps its class name. Before, a parameter that takes one of two record classes with the same fields refused it with `dict fits ... and ...`, while the same call from `python_execution` worked.
- Sandbox (#462): `json.dumps(r)` writes a typed tool result as the object of its fields, and `r.get(...)`, `r.items()` and `r.values()` read them, as `r.keys()` does. Before, `json.dumps` raised `TypeError` and the three methods raised `AttributeError`.
- Council: `council.run` accepts a task title of up to 60 characters, as its documentation says. Before, a title of 41 to 60 characters failed with `SQLITE_CONSTRAINT_CHECK`. Existing databases get the new rule when Vis opens them.

## [v0.5.11] - 2026-11-10

The release runs of v0.5.9 and v0.5.10 failed a test, so these versions were not published. v0.5.11 contains their changes.

### Added
- Providers: Claude Fable 5.2 (`claude-fable-5-2`) on Anthropic and in the Copilot model list (svar 0.7.228).

### Fixed
- Queue: when Esc restores a queued row, its images come back with its text in the TUI and in Companion. Before, the composer got the text `[IMAGE #1]` without the image, and Enter sent no attachments.
- Companion (#460): the dock shows all teams of a session in one chart with one leader lane. A lane takes its name from the task id, so `a5` is A5 in each team. Before, each `council.run` started a new chart at A1.
- Models: `GET /v1/models` no longer sends an output limit of 0, so the SDK accepts the model list again (svar 0.7.229).
- Models: the model pickers, `GET /v1/models` and the saved configuration no longer offer image, video or speech models, such as `wan2.7-image`. They cannot answer an agent turn (svar 0.7.230).

## [v0.5.10] - 2026-11-10

### Changed
- Extensions: Vis pins vis-lang-interface 3.3.3, vis-lang-clojure 1.20.14 and vis-lang-python 1.16.9.

### Fixed
- Syntax guards: the Clojure and Python guards repair again the files that a Python block wrote before it failed. In v0.5.9, the check after the block ran git from a background thread, the host refused it, and no file was repaired.
- One-shot runs: a `vis-agent -- "task"` run no longer gets session introspection (`read_session`, `get_session`, `list_sessions` and their prompt section), also when the `introspection` toggle is on. Nobody can refer to a past session in such a run. Before, the toggle alone decided.
- Usage: a turn now counts the tokens and cost of a response whose code failed after the provider answered, for example when the Python worker stopped. Before, the turn total and the trace lost that response. A failed response that carried its own usage added its cost but not its tokens.

## [v0.5.9] - 2026-11-10

### Added
- Extensions: a `before` op hook can return `vis.with_env(variables)`. This allows the call and gives the variables to it. `vis.call_env()` gives them to the tool. `clj.repl_start` (vis-lang-clojure 1.20.12 and later) starts the REPL with them. Map a name to `None` to unset a variable.
- Automations (#456): `vis-agent automations list|show|create|run|pause|resume|delete` manages automations from the command line. The automations of an extension follow its project: a moved project takes them along, a deleted project deletes them, and a full load that no longer finds the extension removes them. A load with a failed file keeps them. The gateway loads the extensions of archived projects at start, and the extensions of a new or moved project in the background.
- Companion: a bar separates the connection state from the goal in the session header.

### Changed
- Shell: the stdin of a command is now empty by default, so a program that reads stdin gets end of input at once. Before, it waited for hours. `{"stdin": "tty"}` keeps the terminal for a program that reads `sh.type`. `sh.wait` returns early with `waiting_for_input` when a process blocks in a read on its terminal (Linux only). A wait of 30 s or more with no output and almost no CPU adds a note.
- Shell: `sh.wait`, `sh.type` and `sh.stop` now refresh the handle that you hold, in the sandbox and in the extension SDK. A log page stays a separate object.
- Extensions: vis-lang-clojure 1.20.13, vis-lang-python 1.16.8 and vis-spel 0.1.28.

### Fixed
- Op hooks (#459): a hook on a tool of another extension now runs when you write the name that `python_execution` calls, for example `"clj.repl_start"`. The form `"clj/repl_start"` also works. Before, the hook never ran and nothing told you. Vis now logs a warning, and `vis-agent doctor` shows a row, for a hook whose operation name matches no tool. The row names the tool that you probably meant.
- Shell: on Linux, the "No output and almost no CPU" note now uses the CPU time of the wait. Before, Linux `ps` gave an average over the whole life of the process, so a command that worked first and then waited never got the note.
- Fork: a fork of a session, or a fork at a turn, now starts with the Python sandbox state of that turn. Before, it started with an empty sandbox and lost the helpers and variables of the source. Each turn state has the name of its turn id, and one lock for each session covers the snapshot, the turn state, the fork and the delete.
- Sandbox: Vis keeps the turn states of the last 50 turns of a session, and the newest state before them. Archiving a session or a group deletes its turn states, and deleting a session deletes its sandbox state. Old temp files of killed writes are deleted once a day. `vis-agent doctor` counts a hard-linked file once.
- CLI: `vis-agent sessions delete` and `vis-agent projects delete --with-sessions` now send the delete to the gateway. Before, a gateway that had the session loaded kept it, and a running turn wrote the sandbox files of the deleted session again.
- Council: the end of a subagent turn now stops the background shells of that subagent before the leader gets the result. Before, they stayed and held the shared uv cache lock for hours.

## [v0.5.8] - 2026-11-09

### Added
- Python SDK: `vis.ui.bound` gives the limit of a node key from the contract, and `vis.ui.fit` cuts a list or a text to that limit (#453). `vis.testing.bounds` gives the same limits to a test. `python -m blockether.vis.live_check [FILE|-]` checks a view file without Vis: exit 0 when the view is valid, 1 when it has faults, 2 when it cannot read a view: a missing file, empty input, a file that is not JSON or a wrong argument. `LiveRecorder.view_json()` gives the recorded view as wire JSON, and `LiveRecorder(extension=...)` records the view as that extension opens it. An extension that runs outside Vis sets its name with `VIS_OUTSIDE_EXTENSION`.

### Changed
- TUI: opening a session, starting a new session and changing to a different session no longer show a notification ("Opened session", "Switched workspace"). The new tab shows the change.
- TUI: a turn cancel no longer shows a notification when it works. The transcript shows the cancelled turn. Before, each cancel showed "Cancelling current turn..." and then "Cancellation accepted. You can send again.". A cancel that stops nothing, cannot reach the gateway, times out or comes from a subagent session also shows no notification. A message that you send while a cancel runs stays in the editor without a notification.
- Contract: each JSON Schema `$id` is now `https://vis.blockether.com/schema/<name>.json`, and the site serves the schema at that address (#453). Before, the ids named `contract.blockether.com`, `vis.dev` and `blockether.com/vis-contract`, which serve no schema. A cross-document `$ref` now names the file only.
- Live views (#453): the engine, the TUI, the Python SDK, `vis.testing.LiveRecorder` and the host outside Vis now check a view and a patch with one check from `vis-contract`. The cases in `fixtures/live-view-checks.json` hold every host to the same answer. Before, one view opened in one host and failed in another. A node with a fault becomes an error card, and the other nodes stay. A fault of the view, for example a repeated id, refuses the view. A patch with a fault is refused as one unit, also when a later op of the patch fixes the node.
- Live views (#453): no host changes a value of the wrong type. A table cell `3` or `null`, a stat `value_text` `5`, a heading `level` `"3"` and an `is_disabled` `"true"` now give an error card or a refusal.
- Live views (#453): each fault text comes from one message table (`x-vis-error-messages` in `common.json`). A text names the path, the rule and the limit, never a value. A refusal shows at most five faults. A shortcut rule is a view fault in every host. A shortcut to a node with an error card is dropped with a warning, for example `/shortcuts/0 - the node that node_id names is not in the view (shortcut)`.
- Live views (#453): each host applies a patch with the same rules, which `view.json` holds (`x-vis-patch-targets`). After each op, the host checks the changed node and, for `add-node` and `remove-node`, its parent group. The first fault refuses the patch. After all ops, the host checks the view. A patch without ops is refused. An append over the `max_rows` of a table is refused, not cut. A `set` of `window_lines`, `order` or `max_rows` is refused. A `remove-node` of a node that the view does not have changes nothing in every host.
- Live views (#453): each message that a view or a patch writes gets the owner of the view as its author: the extension when an extension owns the view, else the agent. A view that an older engine stored gets the defaults of the schema, for example the button action `activate`. A submit in `vis.testing.LiveRecorder` asks the validator of the extension outside the recorder lock and waits at most 5 seconds for it.

### Fixed
- Live views (#453): a view, a node or a patch with more than ten faults now gives the same faults and the same count in the engine and in the Python SDK (skjema 0.3.5). Before, the engine stopped at ten faults, so the five faults that a refusal shows and the count of the others differed between the hosts.
- Engine and TUI: `VIS_HOME` (or the JVM property `vis.home`) now moves all Vis state: the database, logs, tokens, caches, gateway events, `state.yml` and the Python packages, bytecode and runtime archives in `python/` (#455, vis-python-runtime d3b92c5). Before, a Vis that ran with its own `VIS_HOME` opened and migrated `~/.vis/vis.mdb`.
- Database: a migration no longer removes retired columns, values or rows while another Vis process has the store open (#455). Before, a 0.5.7 candidate removed `session_state.system_prompt` under a running 0.5.4 gateway. Each turn of that gateway then failed with `no such column`, and its restart added the column again without the values. The store now records its schema generation. A Vis with a lower generation does not open the store, and a query that fails on a removed column or table names the newer Vis: "The Vis database was migrated by a newer Vis (schema generation N, this Vis has M). Upgrade Vis, or restart the newer Vis." Vis versions before this fix do not mark the store as open, so a new Vis can still remove columns under them.
- Engine: each finished turn now stores its time (`duration_ms`). Before, the engine stored 0 for each turn from 2026-09-10, because the step loop gives no turn time. The gateway gives an ended turn that stored 0 the time from its start to the end of its last step, so older turns show a time too.
- Companion and TUI: the team table of a turn now shows the leader as the first row, in the dock and in the transcript: `LEADER`, `waited <t> of <T>` (the time in `council.run` and `council.wait` steps), the newest note or the answer, the time and the status. Before, a stored team showed only its agents, and the leader on the Companion timeline had 0 s. The team counts still count only agents.
- TUI: in voice conversation, the words that you speak stay in the editor when you press Esc while the TUI sends them. Before, the queue refused the words because a cancel had started, and then the editor cleared, so the words were lost. Now only the step that takes a message clears the editor.
- Usage: the reasoning tokens of a Claude response are now counted (svar 0.7.226). Before, each Claude step showed 0 reasoning tokens, also when the step spent 28,000 output tokens on thinking. Anthropic sends the count in `output_tokens_details.thinking_tokens`, and svar did not read it. For an Anthropic-compatible endpoint that does not send the count, svar estimates it from the output tokens minus the visible text and tool input, and marks it `estimated?`.
- Review app: the package now needs `vis-agent>=0.5.8`, the first SDK with `vis.ui.fit`. Before, it needed `vis-agent>=0.4.12`, which does not have `vis.ui.fit`, so the app failed to load with an older SDK.
- Review app: the review opens in a repository with many findings (#453). Before, one large log file gave 1890 diff threads, and the engine refused the view, because a diff takes at most 200. The review now shows errors first and tells how many findings it does not show. When the engine refuses a node, the error now names the broken rule of the node's own type, not each possible node type. The error is one short line for each broken rule, with no schema URL, for example `node diff: /threads: the array has 201 items, the maximum is 200 (maxItems)`.

## [v0.5.7] - 2026-11-08

### Added
- Companion: a `file:///` link in a message, or a Markdown link to an absolute path, opens the file preview (#449). An audio or video file plays in the app player, and you can seek in it. The gateway streams the file from disk with `GET /v1/sessions/:sid/fs/file/content`, which answers Range requests. The preview gives the address of the stream with a signed ticket for this session and this file for 12 hours, because a media element cannot send the gateway token. Only an audio or video file that the session can read is served. On Android, the app sends the stream through its own origin, because the WebView blocks an `http://` recording on its `https://` page. Before, the link was plain text, and a recording larger than the 32 MB attachment limit could not play in the app.
- TUI: a `file:///` link that you write in a message is a link. A click opens the file in the default app of the computer.
- Python SDK: `get_session_fs_file_content` reads the stream of a media preview.

### Changed
- Agent: when only the model's own tool can measure a stated target, the model must reach a clear margin over it. In a benchmark, the model measured 11.8 times the original throughput with its own client, but the load generator of the task measured 4.9 times, under the target of 5 times.
- Agent: each reported symptom is a bug, also when a comment or the docs seem to allow it. A mock of a service that the model can reach does not count as a check. The model gives evidence also for each limit that must hold while the change happens. In a benchmark round, the model kept a stall because a code comment allowed it, tested duplicate callbacks only against its own receiver that removed duplicates, and broke live connections while it measured only throughput.

### Fixed
- Companion: after a swipe back from a session, the session list stays in its own place. Before, a swipe that started in the frame after an unfinished swipe went home kept the list one third of the width to the left, with an empty strip on its right, until the app started again.

## [v0.5.6] - 2026-11-08

### Changed
- Agent: the core prompt tells the model to be concise. It writes only the prose and the code that a step needs. In a benchmark, the model spent about two thirds of its time on writing output tokens.
- Agent: the core prompt tells the model to call the signatures that the prompt shows, without an `inspect.signature` probe first. It changes an existing file only with `patch`, never with `write_text` or `str.replace`. A check counts only when its expected result comes from outside the change, and the model runs the result as its user does and gives evidence for each requirement of the task. In a benchmark, 60 of 279 steps had a signature probe (110 probes in total), and five failed tasks had a check that compared the result with the model's own assumption.

### Added
- Sounds: the gateway can play a sound when a turn finishes, when Vis waits for your answer and when a turn fails or stops (#308). Turn it on in the **Sounds** section of the TUI or Companion settings. It is off by default. A preset gives one sound to each of the three events. Vis includes five built-in presets (Classic, Glass, Soft, Minimal and Bright) with CC0 sounds from Kenney Interface Sounds. You can save your own presets: each sound is a built-in sound, a path to your own file, or no sound. The settings editor plays a sound before you save it. Subagent turns, Council turns and quiet turns play no sound. The Python SDK and extensions choose, save, delete and preview presets with `vis.sounds`. The sound plays on the computer that runs the gateway: `afplay` on macOS, PowerShell on Windows and `pw-play`, `paplay` or `aplay` on Linux.
- Settings: a setting can hold a structured value with its own editor in the TUI and the Companion app. The first one is the sound preset editor. `state.yml` keeps such a value as YAML.

### Fixed
- Python: a prepared extension or project environment stays prepared after you copy it with tar, `cp` or a container image layer. The stamp of the environment now counts the mtime of `site-packages` in whole seconds. Before, these copies dropped the milliseconds of the mtime, so each start ran `uv sync --check` and the bytecode compile again. In a benchmark container, this added 5 to 16 seconds to each start.
- TUI and Companion: the status line of a running turn names a tool that still runs. Before, when a block ran two tools at the same time with `gather`, the status line kept the last tool that started. When that tool ended first, for example an `npm` command, the line still showed it while Vis waited for the slower tool, so the turn looked stuck on the finished command.
- TUI and Companion: the role column of a team table has the same width in all teams, the width of the longest role (`IMPLEMENT`). Before, each team fitted the column to its own roles, so the titles of two teams in the dock did not line up. On a wide screen, the Companion shows a line between the columns of the team table and of the timeline, and it shows the status as a word, such as `DONE` or `FAILED`, not as a mark.
- Companion: the **Allowed tools**, **Turned-off tools** and **Workspace paths** settings show their name and description one time. Before, the row showed them and the list under it showed them again.
- Desktop app: when macOS stops the web content process of the window, for example to free memory during sleep, the app loads the page again. Before, the window stayed white until you selected **View > Reload** or started the app again.
- Speech: the gateway now unloads a voice model that nothing used for 5 minutes, and it keeps the loaded voice models under a memory limit of 4 GB. Before, each loaded model stayed in memory until the gateway stopped, and a long podcast render kept two transcription models loaded after it ended. Two settings in the **Voice** section change the limit and the idle time. `/healthz` lists the loaded models and their sizes (#448).
- Companion: the app writes much less data to local storage. Before, each change of a session row wrote all of the saved cache again, about 1.8 MB, and a poll often did this more than one time. The storage log of the desktop app grew by about 37 MB each minute and by gigabytes in a long run. The web app and the mobile apps use the same code. Now each saved snapshot is one storage item, and the app writes only the items that changed. It writes at most one time in 30 seconds, and it writes the remaining changes when the window goes to the background. The cache keeps the settings and the default model of the 10 most recent sessions, not of all sessions. The app writes the stream positions of the sessions every 30 seconds and when the window goes to the background, not every 2 seconds. The first start after the update moves the old cache into the new format.
- Companion: each poll asks for the session groups of a project with the validator of the last answer. If the groups did not change, the gateway sends 304 and no body. Before, each poll downloaded the groups of each visible project again. The diagnostics showed these requests as equal `/v1/session-groups` requests, because a diagnostics record does not keep the project path.

## [v0.5.5] - 2026-11-06

### Added
- TUI and Companion: a bare `http://` or `https://` URL in a message that you send is now a link (#446). The TUI underlines it and a click opens it in the browser, also in a queued message that a running turn received. The Companion shows it in the link style and a click opens it outside the app. Punctuation after the URL, such as `.`, `,`, `?` or an unmatched `)`, is not part of the link. A URL in inline code or in a code block stays text. The text that the model gets and that the session keeps does not change.
- Goals: `/goal --clear` forgets the current goal. Goal work stops, the model does not see the goal, and the TUI and the Companion hide it. The command is idempotent.
- TUI and Companion: the session row menu has Copy session id, after New session.

### Changed
- Goals: the session keeps only the goal status. The model sees `session["goal_status"]` only for an active, paused, blocked or budget-limited goal, and the goal rules come only with it. A goal has no reason now, and a migration removes the goal history. The TUI button shows `Goal: <status> - <time>`, and a complete goal leaves the TUI footer and the Companion header. A blocked or complete reply starts with a bold heading and uses short sections.
- Automations: the model cannot create, change, run or delete automations. Use the Companion app, the TUI or the Automations API. The Companion form now edits webhook payload filters.
- Gateway: the ready frame sends all team rows, and the GET operation on `/v1/sessions/:sid/agents` is removed. Protocol 22 needs gateway 22, so update the TUI and the Companion with the gateway.
- Extensions: `vis-agent extension sync --prune` also removes old GitHub versions of each package (#444). Each update kept the old version directory and its environment, about 70 MB or more. Prune keeps the active version and one other version, the rollback version or else the newest one. It never removes a local source link or a version that a running Vis process uses. The output shows each removed version as `pruned`, and a dry run shows it as `would-prune`.

### Fixed
- Providers: a `/reload` in one session no longer causes a false authentication failure for a Python provider in another session (#445). A token function that cannot start no longer starts a sign-in.
- grep: after a write, grep refreshes only the written paths, not the whole index (#442). On a large tree, the grep after a write took minutes and timed out after 30 s. `next(r)` on a capped grep result gets the next page again.
- CLI: a run with `--persist` and `--db PATH` writes the session to that store, not to `~/.vis/vis.mdb`. A second run with the same `--db` directory works.
- Providers: a connection that the provider closes during the TLS handshake (`Remote host terminated the handshake`) is now a transport failure that Vis tries again (#447). Before, the error had no category, Vis did not try again and the turn failed. The provider did not get the request, so the retry is safe. A certificate failure stays a failure. svar 0.7.224 contains the fix.
- Extensions: preparation removes the automatic environments (`.venv-<hash>`) of a Python that no longer exists. Each native release has its own Python, so each deployment added one environment to each extension, about 150 MB, and kept it after the release was removed. Startup then removes the bytecode of these environments. A project `.venv`, a link and the environment of an existing Python stay.

## [v0.5.4] - 2026-11-04

### Added
- Apps: a diff toolbar button or menu can show an icon instead of its label (`icon="refresh"` or `icon="more"`). A button can mark the current choice with `is_selected=True`. A group in a menu opens a submenu.

### Changed
- Review: the review app has one compact toolbar like the T3 Code diff panel: a scope menu with a Checkpoint submenu, a refresh icon and one More actions menu. An idle app shows no status row. The Companion shows the file rows with syntax colors, and the side panel opens at 42% of the window (360 to 560 px). The TUI menu legend marks the current choice.

### Fixed
- Gateway: a turn that runs when the gateway stops continues when the gateway starts again. Before, each continued turn failed at once with `A PRIMARY KEY constraint failed (UNIQUE constraint failed: session_turn_soul.id)`.

## [v0.5.3] - 2026-11-04

### Changed
- Build: native binaries use GraalVM CE 25.5.5.0.3 (JDK 25.0.5.0.3). They used GraalVM CE 25.3.4.1 before.
- TUI: a global notification shows in its own card in the top-left corner of the window, over the header. A session notification stays in the top-left corner of the transcript. Both cards keep the same left margin. When both show, the session card is under the global card, with one empty row between them. Each card has its own page counter.
- Export: an HTML export (`vis-agent sessions export ID --html`, `/export`, `transcript.html`) is the web app's own transcript page with the session in it. It looks the same as the session screen in Compact mode, with images and subagent teams, and opens without a gateway or network.
- Export: a Markdown export (`--md`, `/export`, `transcript.md`) shows each turn as Compact mode does. Each note has one folded digest with the same counts and times as the web row, for example `3 mutations · 1 observation · 4.0s`. It is about half the size of the old step dump.
- Export: an HTML or Markdown export starts with a closed Metrics section. Open, it fills the column width and shows the session metrics of the session list: tokens, cost, turns, calls, tools, tool failures, subagents, prompt cache, model and active time.
- Export: under Metrics, a closed `Failed tools` section lists each failed tool call with its step, first error line and code. In HTML, a row opens its turn.
- Companion: the session metrics panel shows `Tool failures`, the tool calls that ended with an error, a timeout or an unsuccessful result. `GET /v1/sessions/:sid/usage` returns it as `tool_failure_count`.

- Companion: a live view table keeps one cell for each column on every width, with a header band and column rules. On a phone, a narrow table scrolls inside its frame.
- Companion: the Providers band has the add mark, and the provider offers stay on one line in their own band.

### Fixed
- Companion: a provider sign-in on Android finishes after a magic link. The app refused every Android sign-in at once, and a machine that went offline while Chrome was open cancelled the sign-in.
- Companion: a provider sign-in on iOS uses the Safari sign-in of the phone, so a magic link or a saved login completes it.
- Companion: a provider or MCP sign-in continues when a machine moves from its LAN address to its tailnet address.
- Companion: Council shows `Show more` only when the text is cut.
- Companion: the live view `Interrupt` button has more space above it.
- Shell: a command in the PTY no longer waits at a prompt. For example, `git commit` without `-m` opened vi, and git, gh and pip waited for credentials.
- Python: `inspect.getsource` returns the source of a class that a sandbox block defines, also in a later block, after a snapshot restore and for a class that a decorator rebuilds (#437).
- Companion: a provider or MCP sign-in starts behind a reverse proxy that adds the gateway token. The web app refused it with `Pair this gateway before starting sign-in.` and sent no request. It shows that message now only when the gateway answers 401 (#441).
- TUI: the session list shows times in the local time zone, like the transcript. It showed UTC times before.
- TUI: the rule under the heading of a notification card is exactly as wide as the heading, so it never reaches the close mark.
- TUI: a notification card has whole rounded side lines and one empty column between each side and the text. Its page counter shows `1/3` without arrows, on the row over the bottom border; a click on it shows the next notice.
- Companion: the Android release retries a Google Play token request after a closed connection.
- grep: a wide search stays inside its time budget. A search with no hits read every file of a large tree for minutes while the content index was still building. Now each native page stops at 1.5 s, and a cut search says `truncated_by: time` with a hint to narrow it (#438).
- grep: a large content index build no longer makes other index scans in the gateway fail with `File index scan did not complete in time`. `com.blockether/fff` is at 0.12.16, which builds content indexes on their own thread pool (#438).
- grep: when only the file NAME list is capped, line 1 says `file NAME matches capped by limit`. It said `capped by limit` with 0 content hits before (#438).
- grep: `com.blockether/fff` is at 0.12.17 with the upstream fff fixes. A grep on a very large tree no longer misses hits through shared index columns. Git status on a large repository no longer takes minutes.
- grep: the first search after a write no longer waits for a full rescan of the tree. That rescan waited for the whole content index, so on a large tree it timed out after 30 s every time and the index was built again. Now the search refreshes only the written paths, in a few milliseconds. A change during the content index build also stays visible. `com.blockether/fff` is at 0.12.19 (#442).

## [v0.5.2] - 2026-11-04

Vis v0.5.1 was not published, because its native release checks failed. v0.5.2 contains all v0.5.1 changes.

### Fixed
- TUI: the native binary opens the `C-x` command palette again. A reflective key comparison crashed it. The artifact inspector and the agent team wait have no reflective calls either.
- TUI: a notification card takes clicks only on its close mark and its page arrows. A click or a drag on the rest of the card goes to the transcript under it.
- Python: an extension imports its own editable project before a shared copy, also when the project installs an import hook, for example setuptools with a remapped package (#226).

## [v0.5.1] - 2026-11-03

### Added
- CLI: `vis-agent sessions export <ID> --snapshot PATH` writes a `.vissnap` snapshot, and `vis-agent sessions import PATH` restores it as a new session. Use them to continue a session on another computer. The import uses the current folder as the project folder. `--root`, `--group` and `--key` change this.
- Notifications: the TUI and the Companion show `vis.notify` as toasts. Many notices share one card with a `1/N` pager, a close mark and a countdown bar.
- Notifications: `vis.notify(..., scope="session")` keeps a notice in the gateway until a client opens that session. `scope="global"` goes to every open session.
- Review: the `vis-review` extension records each write with its checks and an undo. The TUI and the Companion show its diff in a T3 Code style panel, with changed pictures.
- Apps: a live app can belong to a session or be global. It can show inline, and it has picture, log and timeline nodes.
- Apps: a button can have a key. The Companion shows each key once, and the TUI lists app keys in a `?` menu.
- Companion: `C-x` keys and a command palette open inside the session pane.
- Agent team: the Companion shows a team timeline with a leader lane and the current step of each agent.

### Changed
- Provider: conversations on the direct Anthropic API use Message Threads by default. Vis sends only the new messages while a thread is available. Set `extra_body.thread` to `null` to disable threads, for example for zero data retention. Svar is pinned at 0.7.221.
- Provider: Vis no longer offers GLM-5.2, which Z.AI deprecated on the Coding Plan. The Alibaba preset, the CLI examples and the guide use `glm-5.3`. A `vis.yml` that names `glm-5.2` still works where the provider serves it. Limits from a live model list apply only to the same exact model id. Svar is pinned at 0.7.223.
- Python: all extensions of a session run in one worker.
- Agent team: the gateway pushes team rows to the clients that watch them. The clients no longer poll.
- Releases: release assets have Sigstore attestations (#435).
- TUI: the session title is at the left of the header.

### Fixed
- Sessions: a snapshot from an older database restores on a fresh install. Before, the restore stopped with "table session_attachment has no column named commentable". An older database keeps columns that the schema no longer has. The restore now writes only the columns that the target database has.
- Releases: each `beta-<commit>` release publishes `vis-agent` and `install-vis-agent`, and its `SHA256SUMS` lists them, like a stable release. `install-vis-agent --version beta-<commit>` takes the command from that beta, so `--sha256` pins it. A beta without `SHA256SUMS` stops the installer before it downloads the command. Betas published earlier still use the verified installer command (#434).
- Provider: Claude Sonnet 5.5 on GitHub Copilot runs again. Before, each turn stopped with "Model limits unavailable" and sent nothing. The bundled model catalog now has its limits. When a live model list gives no valid limits, the gateway log shows the limit fields of the provider's entry. The configuration guide shows how to set verified limits in `vis.yml`. Svar is pinned at 0.7.222.
- Gateway: Council children stay alive when the gateway restarts.
- Loop: a turn that is cancelled during a model call keeps its streamed text.
- Python: extension workers stop after a reload, and cached modules use the new extension context.
- Python: the language hooks of every extension run in a session again. Before, the session worker could evaluate two extensions at the same time. Then `vis-lang-clojure` registered nothing, and a context could show the data of another extension.
- Python: an extension with a project environment imports its own editable code before the shared packages (#226).
- Sandbox: `npx` no longer waits at its install prompt.
- Contract: the SDK and the engine bundle ship the keymap schema.
- Dependencies: Jackson is at 2.22.4 and 3.2.4, for scanning alerts.

## [v0.5.0] - 2026-11-02

### Changed
- Python: after each block, a gateway session sends only the changed parts of its snapshot. Before, it sent the whole snapshot, which can be several megabytes. Vis sends the whole snapshot again when the parts do not match.
- Companion: "Show more" and "Show less" open and close long messages and agent team rows with an animation.

### Fixed
- Provider: an overload (HTTP 529) that arrives after the model starts to think is sent again on the same provider. The turn no longer fails with "Provider gateway unavailable". Svar is pinned at 0.7.220.
- Sandbox: a killed process no longer leaves a partial Python session snapshot. Vis replaces the snapshot and its spill files in one atomic step, as owner-only (600) files.
- Sandbox: when the saved values of a Python session are larger than the snapshot budget, the newest values are kept first. Before, names early in alphabetical order took the budget, so a restart could lose the newest values. The Python runtime is pinned at `dd35c87`.
- Tests: the test suite writes its sandbox snapshots under `target/`, not into `~/.vis/sandbox`.
- Doctor: `vis-agent doctor --purge` reads the session database. Before, it passed only the database settings, so every row read was empty, and live drafts looked like orphans.
- Doctor: `vis-agent doctor` and `--purge` report sandbox snapshots of sessions that have no row and the temp files of killed writes. Each item must be untouched for the cutoff (14 days). Vis never deletes these files on its own.

## [v0.4.13] - 2026-11-02

### Changed
- Agent team: the session row and the session detail carry the team summary of a leader. The Companion and the TUI show a running team at once, not after the next 3-5 s poll. The Companion keeps the last team of each session between session switches.
- Agent team: the gateway sends `session.team_updated` on the leader stream when a child starts, ends or is cancelled.
- Python: the block time includes the checkpoint after each block. Linux native logs keep their timing data when an RSS read fails.

### Fixed
- Subagent sessions: the TUI and the Companion show no prompt. The Companion shows one header with the path from the leader, and it renders the task as Markdown.
- Release: the dependency audit lists the current Python runtime pin.

## [v0.4.12] - 2026-11-01

### Fixed
- Gateway: a hang capture frees its slot before it returns the report. A second capture right after the first no longer returns busy without a report. v0.4.10 and v0.4.11 failed their release checks on this and were not published; v0.4.12 carries their changes.

## [v0.4.11] - 2026-11-01

### Fixed
- Release: the dependency audit lists Svar 0.7.218.

## [v0.4.10] - 2026-11-01

### Changed
- Performance: the gateway reuses whole-store session reads until the store commits. `GET /v1/sessions` takes 11 ms instead of 68 ms on an unchanged store, and its head window 7 ms instead of 72.5 ms.
- Performance: the session list reads the newest state of each turn once. Turn stats take 47 ms instead of 74 ms.
- Performance: the replay ring finds replaced frames from its tail. A journal replay takes 3.9-6.9 ms instead of 40-75 ms.
- Performance: the environment digest checks 18 marker names, not a full listing of the workspace root. An iteration in a workspace with 60,000 files takes 16 ms instead of 228 ms.
- Performance: the TUI paints clean lines from cached cells, and it keeps unchanged layout heights, selection rows and footer layouts. A steady 300-turn frame takes 0.41 ms instead of 0.70 ms.
- Memory: the context and Svar no longer keep weak or identity caches. Live gateway heap grows about 5 MB less over 100 turns. Svar is pinned at 0.7.218 again.

### Fixed
- Contract: the schema registry resolves every document that a `$ref` names. `council.publish` with `files` no longer fails with `cannot resolve $ref "agents.json#/$defs/files"`.

## [v0.4.9] - 2026-11-01

### Changed
- Performance: a fold pass reuses the resolution of each plain scope fold. Applying summaries takes 1.8 ms instead of 3.5 ms, and the pre-fold stage of a long session takes 7.6-10.1 ms instead of 11.9-15.6 ms per iteration.

### Fixed
- Python: the gateway publishes its prestarted shared worker only after the warm-up. Startup extensions no longer load during the warm-up and lose their host APIs.

## [v0.4.8] - 2026-11-01

### Changed
- Performance: the gateway counts its replay ring once per append and keeps small replay frames in their descriptors. An append takes 0.43 ms instead of 2.36 ms at 1950 frames.
- Performance: a transcript page reads its rows in one batch and encodes canonical rows once. Only the window rows are read. A 200-turn transcript takes 41 ms of handler time instead of 55 ms.
- Performance: the gateway starts the shared Python worker with the daemon. The first session request takes 328-512 ms instead of 459-1129 ms.
- Performance: Svar 0.7.219 caches the wire form of each message. A request body of 1000 messages takes 1.4 ms instead of 16 ms.
- Performance: a budget fold searches from the oldest unit up, and fold scopes parse without a regex. The pre-fold stage of a long session takes 6.5-14.5 ms instead of 20-38 ms per iteration.
- Performance: the context counts a repeated message or an unchanged group by its identity. Iteration records reuse their scopes.
- Performance: the store reuses the formatted SQL of a repeated read, and YAML configuration reads skip path resolution. A read takes 4.8 us instead of 37 us, and a YAML read 11 us instead of 43 us.
- Performance: operation hooks resolve once per call. Workspace roots resolve once per workspace value.
- Performance: Python extension callbacks get the session root in their env. The syntax guards of vis-lang-python and vis-lang-clojure save one host call per context call.
- Performance: the TUI uses Lanterna 3.1.5-vis.60. A screen fill takes 4 us instead of 54 us, and a frame takes 15-25% less time.
- Performance: TUI render caches share one bounded Java LRU cache, and a block layout is kept. A stream frame takes 3.4 ms instead of 4.8-6.3 ms.
- Performance: scene triangles fill in Java, router rows convert once per response, and the tab snapshot uses a constant template. A TUI key reaches the terminal at p90 1.2 ms instead of 3.4 ms.
- TUI: Java render passes moved from vis-tui-render to vis-presentation and Lanterna.

### Fixed
- Extensions: after hooks run once for each tool call, not twice.
- Settings: a secret row omits a null inherited value, so the settings catalog fits the gateway schema.
- Workspace: cwd-root accepts a string cwd.
- TUI: Clojure code blocks in REPL activity have colour. A scroll ease parks only for the rest of its tick.

## [v0.4.7] - 2026-11-01

### Added
- Diagnostics: the TUI logs its startup phases. A first extension load logs its phases and its wait behind another load.

### Changed
- Performance: the loop keeps its request token estimate across prompt-cache marks. Svar preflight reuses the message token counts of Vis.
- Performance: stdout that fits the ceiling by its UTF-8 size needs no token count. Fitting results keep only a mark in the clip cache.
- Performance: the context reads all prior turns in one query, instead of two queries for each turn.
- Performance: fold checks index scopes once per request and compare only folds that share a scope. A long folded session takes about 120 ms instead of about 310 ms per fold.
- Performance: each schema document compiles once (skjema 0.3.4). The view root takes 13 ms instead of 411 ms.
- Performance: extension stamps and files are hashed as bytes. The OpenRouter catalog is shared and saved to disk, so the first router build takes 5 ms instead of 265 ms.
- Performance: the GitHub Copilot Keychain token is read once each minute. A session model read takes 2.6 ms instead of 20 ms.
- Performance: the session list reads turn stats and workspaces once for each page. 20 rows take 13 ms instead of 25 ms.
- Performance: gateway clients send one request for each provider read. The TUI startup after an idle gateway takes 91 ms instead of 492 ms.
- Performance: a TUI keystroke repaints only the input. It reaches the terminal in 3.5 ms instead of 11.5 ms. An unchanged team refresh does not repaint.
- Performance: the Companion reads session controls again only after a dropped connection. A page load does not wake every subscriber. A session opens with 31 requests instead of 47.
- Performance: capability reads hash each voice reference clip once. A machine store write that changes nothing is skipped.
- Performance: in debug mode, Jetty logs at INFO. Svar 0.7.218 arms its watchdog only while requests run.
- Performance: the session list reads the store facts of a page in one batch. 100 rows take 8 ms instead of 20 ms.
- Performance: a whole transcript reads the iterations of all turns in one batch. A short transcript takes 4 ms instead of 15 ms.
- Performance: a session stream opens without a parse of the whole journal. It takes 0.8 ms instead of 2.5 ms.
- Performance: a TUI scroll moves the transcript rows with a terminal scroll region. A page scroll sends 17 KB instead of 57 KB.
- Performance: the loop renders each settled prior iteration once and reuses it. The history suffix of 3000 iterations takes 2.6 ms instead of 33 ms.
- Performance: request health counts message framing only for labelled parts. 2000 messages take 1.9 ms instead of 4.9 ms.

### Fixed
- Activity: argument groups and message keys ignore the log print caps. Long or deep arguments no longer merge.
- Digests and stored EDN ignore the log print caps. A change past the first 100 packages now refreshes extensions.
- OpenRouter: the saved catalog keeps every model.
- View: a restore that drops an owned picture saves the list again.
- Python: a store sweep of another process no longer deletes guest modules while this process stages them.
- Logging: every error that the engine catches and handles is now logged with its context.
- Gateway: a failed session list read logs a warning with the read name and the error.

## [v0.4.3] - 2026-10-31

### Added
- TUI: one sidebar menu on `?` replaces the row menus and `+` buttons. C-x t keys control agents, and the agent dock has a new style.
- Editing: `patch` re-indents an edit when its whole indentation is off by the same amount.
- Extension SDK: `vis.write_private_file` writes a file atomically with owner-only (0600) mode.
- Python: the log names the owner, role and start time of each Python worker.
- Diagnostics: the gateway logs each request slower than 250 ms with its route and status. The loop logs the time, memory, GC pause and history render of each iteration. A slow TUI frame names its pass and its GC pause.

### Changed
- Activity: `council.publish` leaves no row. The team notes already show each Council message. Older histories keep the rows that they recorded.
- Council: agents write Council content in Markdown, and Council requests show as Markdown blocks.
- OAuth: Vis logs each token refresh once, for providers and MCP servers, without secrets. Token files are written atomically with owner-only mode.
- Sandbox: a block cannot replace a bound tool or helper with `global <name>`. It gets a clear error.
- Sandbox: `asyncio.timeout` stops a wait at its deadline. Stop interrupts waits on `threading` events, queues, joins, conditions, semaphores, barriers and futures.
- Performance: skill discovery skips ignored trees. It takes 42 ms instead of 5 s in a large workspace.
- Performance: the voice model loads on the first recording, not at startup. This saves about 1.6 GB of idle memory.
- Performance: long sessions keep earlier tool output projections after a history reload and GC. 30 large outputs take 3 ms instead of 250 ms.
- Performance: TUI repaints beside an unchanged project rail take 0.4 ms instead of about 10 ms. Faded cells are reused across frames.
- Performance: the loop prices the history once per iteration and reuses token counts of unchanged history groups. The tokenizer loads at startup.
- Performance: a context render derives configuration, session settings, MCP server definitions and the workspace view once. The git work tree is reused while `.git` stays the same.
- Performance: validation errors are faster with skjema 0.3.3. Bundled native libraries are staged at stable paths.

### Fixed
- Fork: a fork at an earlier turn keeps the prompt cache.
- Python: a `SyntaxError` from `eval` shows as a runtime error. The staged SDK engine comes first in `blockether.vis`.
- Gateway: sessions that the SDK creates are filed in their root project.
- Companion: long code lines wrap and do not scroll sideways.
- CLI: `--debug` writes console logs to stderr.
- Context: a fold key that mixes `-` and `..` gets an error that names both meant keys.

## [v0.4.2] - 2026-10-30

The `v0.4.0` and `v0.4.1` tags were not published: their release checks failed.

### Added
- Sandbox: `VIS_RUNTIME_DIR` keeps temporary files and the control socket of each Python worker in a task directory, not in `/tmp` (#423).
- Live views: `view[id].replace(rows)` sets every row of a table in one step. A selected row that is in the new rows stays selected (#428).
- Examples: the live apps example adds Asteroids, a game that you play with the keyboard in the TUI and the Companion. It sends at most one patch each tick and stops when it pauses.
- Live views: a `scene` node draws a 3D world that Python describes with meshes, places, turns and colors. The Companion draws it with WebGL and moves objects smoothly between ticks at the frame rate of the screen. The TUI draws the same scene with `▀` true-color half blocks. A tick sends only the keys that changed. Asteroids now uses a scene.
- Apps: an attached app keeps its state and has Save and Send (#421). Apps get shortcuts, extension key bindings and button variants (#430). An app or HTML page can give the model a note.
- Council: the TUI and the Companion show the title, result and timeline of each subagent. A leader can pause to ask the person a child's question. A follow-up ping replaces `council.resume`, and a task can have 65536 characters.
- TUI: Zen mode hides the header and footer, centres the transcript and shows pictures and text files beside it. C-x commands use two-level keymaps, and extensions can add their own C-x e group.
- TUI: Tab and Ctrl+O move focus between areas. Attachments and pictures show as tables with thumbnails, and C-x O opens a picture. Mermaid pie charts draw as a disc.
- TUI: the agent dock shows each team as a role table with status and time.
- Companion: Zen mode with side pictures. The desktop app saves an opened artifact with `Save…` in the native save panel and remembers the last folder.
- Extensions: a function can run on a key press and notify the clients.

### Changed
- Agent: the system prompt tells the model to use `$TMPDIR` or `tempfile`, never a fixed `/tmp` path (#423).
- Settings: Subagents is a stable setting under Council and is on by default. While Council is off, subagents are off and their row is locked.
- TUI: settings rows have no leading mark, because the value column gives the state. Each header is bold and has one blank line above it. Subsection names line up with the setting names under them.
- Agent: the core system prompt is a short state machine. `ls`, `cat`, `grep` and `patch` have signatures and examples.
- Context: workspace paths under the home folder show as `~/`.
- Performance: a reload lists work tree files with git and shares one package context (#422). The Companion opens sessions faster and loads earlier turns when you scroll. App frames stay out of the session journal.
- Extensions: Vis pins vis-spel 0.1.24 (Spel 0.9.52), vis-lang-interface 3.1.0, vis-lang-clojure 1.20.2 and vis-lang-python 1.16.1.

### Removed
- Council messages have no kind. `council.publish` and `council.wake` refuse a `kind` argument, and entries and threads have no `kind` field. The TUI and the Companion no longer show a kind label on a Council turn.
- At its first start, Vis drops the `kind` column of Council entries. An old automatic complaint now has the source `host`.
- Council Rooms.
- Gateway: `/fs/image` and the SDK call `get_session_fs_image`. `GET /v1/sessions/:sid/fs/file` answers every preview with its kind: text, image or binary (#432).

### Fixed
- Subagents: a wait that shows the new Council messages of a running child no longer fails with `kind is missing` in the Python SDK.
- Python SDK: `vis.ui.table` refuses text columns where you write them and names the `vis.ui.table_column` fix. The test recorder refuses a live group without an id, as the engine does. Both test hosts drop the selection of rows that a clear or remove takes away (#428).
- TUI: scrolling a turn with large Activity output and code results is fast again. A frame clips and anchors only the rows that changed.
- Live views: a `scene` moves smoothly between ticks in the TUI too. The TUI eases each object at about 60 frames a second and paints the scene about 3.7 times faster.
- Live views: the Companion fits each scene ease to the measured time between patches, so a late patch does not stop an object.
- Examples: a live app ticks at a fixed rate. A slow paint or gateway call no longer makes the game slower.
- Live views: app frames stay out of the session journal and the replay of the transcript. The app record keeps the current picture. A playing game no longer fills the session event files.
- Live views: an app view no longer freezes after a few minutes. A race let a frame wait for a flush that never came.
- TUI: an app applies a frame that holds several patches without a full read of the view. A game in the TUI uses about a third of the CPU that it used before.
- Live views: the record of a busy app stays small. Vis rewrites a large record as the last picture of the app, and log nodes keep every line. After 4000 ticks of Asteroids, its record holds 234 KB, not 3.1 MB.
- Live views: an app that a gateway restart reads back keeps the action of each button as the engine term, not as text.
- Examples: a live app stores its data only when the data changes. Asteroids stores only its best score, not the game on each tick.
- Jail: a read rule also closes writes, and git can read its configuration (#420).
- Python: workers and their children stop on exit and after `shutdown-agents`. Each embedded Python has its own extension environment. A `~/` workspace path expands against the host home.
- Patch: a near match shows its whitespace (#424).
- Extensions: nested record arguments are built again by their class (#427).
- Session: a fork keeps the prompt cache prefix.
- Gateway: a spawned gateway keeps SIGINT and SIGQUIT. A pressed picture opens in the image viewer (#432).
- Companion: no more iOS scroll-up jumps in the transcript. A cached running turn replays the frames that it missed. The keyboard band and sheets stay still under the keyboard.
- Browser: a managed Spel profile keeps its cookies when a reservation changes between headed and headless mode (Spel #149).

## [v0.3.4] - 2026-10-26

### Added
- Speech: the local `qwen3-tts-local` engine speaks and clones voices. Its models are in the assets pack.
- Python SDK and extensions: `vis.speech` lists voices, speaks, transcribes and manages custom voices (`add_voice`, `update_voice`, `remove_voice`).
- Live views: components, grid and wrap layouts, fast live tables, and panel views with header pins in the TUI and the Companion. The components are under `vis.ui`.
- Subagents: roles with marks, an agent team card in the TUI and a team dock in the Companion. People can answer subagent questions in a questions inbox and see their live work.
- Tools: allow and deny lists for each tool (#416).
- Settings: extensions can declare text and secret settings.
- TUI: attached pictures show as a gallery. The image viewer can zoom and move a picture.
- Companion: subtitles show as a timed transcript. You can edit an automation from its row.
- Evals: decision margins in comparisons, and an import of OpenAI MRCR as long multi-turn tasks.

### Changed
- Gateway: queued and running turns survive a gateway restart. A drain parks the running turns, and the next gateway resumes them (#419).
- Sandbox: sessions reuse the host Python, so each block starts faster.
- TUI: the project sidebar has one-line rows with bullets under nested groups. A session row menu has a session section and a group section. The search scope is beside the query.
- Companion: Live Views are readable dashboards (#417).
- Agents reproduce a reported symptom before a fix, fix the whole class of a bug and run the full test suite once, before a commit.

### Removed
- The experimental Improve feature is gone. This includes the Improve register and its review, the `improve` and `improve_mode` settings, the `/v1/improve` routes and their SDK calls.
- The TUI and the Companion no longer have Improve screens or the C-x e command.
- A failed `python_execution` no longer creates an automatic Council complaint.
- At its first start, Vis drops the Improve tables of an older store. If your configuration still has an `improve` section, delete it.

### Fixed
- Speech: transcriptions and syntheses can run at the same time.
- Context: an overflow folds whole turns and keeps the earlier gists. Fold hints name the turn key of a chat turn.
- Python: a block global with the name of a builtin no longer breaks the sandbox.
- Python SDK: `LocalEngine` exchanges are safe from more than one thread.
- Extensions: extension panels stay alive and can be driven from threads.
- Settings: they load from the merged configuration.
- Workspace: `/cd` keeps the project of a session with its root.
- Search: the hidden and ignored flags of `grep` work independently.
- Companion: a blank page shows a recovery surface and recovers without a manual reload. HTML pages that read storage run and show their errors (#418). The scroll position holds during iOS momentum.

## [v0.3.3] - 2026-10-23

### Added
- `install-vis-agent --version beta-<commit>` and `vis-agent update beta-<commit>` install exactly that published beta. A missing, incomplete or unverified beta stops the installation and never falls back to the latest beta (#409).
- Evals: each round writes a report with pass@k, pass^k and Krippendorff's alpha. The evals agreement result now also contains `alpha`.
- TUI: C-x A archives the current session.
- Evals: a Harbor task can have several user turns. Give `write_task` a list of user messages. All turns run in one session, and the run joins their trajectories. You can import Lost in Conversation and LongMemEval tasks.
- Python SDK: `final_answer()` returns the final answer of a turn.

### Changed
- After Reload extensions in Machine settings, the Companion shows a short summary. Directories and extension names are under Details, and failures stay visible (#411).
- The gateway registers an unchanged extension only when a session uses it, and loads for an open session go before background loads. Gateway start and the first turn in a project are faster (#407).
- Council: a grant that the child already has is a no-op. A child's `read_only` or `deny` rule wins over a write grant, and the error names the conflict. `council.resume(files=...)` sets the file scope of the resumed turn (#414).
- Companion and TUI show the agent team outside Activity, with a short summary on each agent row. Council lifecycle rows no longer repeat each subagent answer on every wait and resume.
- Settings: the snapshot limit is under General.
- Each turn's transcript shows the subagents that the turn started. The agent team list also shows the open question that a subagent asks its leader.
- Svar 0.7.214.

### Removed
- The `prompt_cache_keepalive` setting is gone. Vis always keeps the provider prompt cache warm during a running turn.

### Fixed
- A provider content filter now shows its own card with the provider's reason and the flagged categories. Before, it showed "Provider stream interrupted" and said that the terminal marker was missing (#413).
- A provider that several projects register now resolves for sign-in, sign-out, limits and models in the TUI and on the machine (#410).
- Companion: Enter now confirms a session delete that you open with Delete or Backspace. The focus stays on the safe answer, and Enter after Tab presses the focused answer (#412).
- Companion: an unfinished edge swipe no longer leaves the session list shifted to the left.
- Companion: a short line before inline code that is wider than the column no longer stretches its word gaps.
- In summarized steps, the running step and its code stay visible below a closed digest.
- A live view that a person stopped stays closed. Before, a model loop opened it again at once.
- Codex WebSocket handshakes no longer stall when many processes exit at the same time.
- A uv installation that times out keeps the output that uv printed before the timeout.
- The native binary accepts thread dumps and diagnostic attach.
- After `/reload`, each extension tool call runs the tool that it names. Before, an added, removed or reordered tool could run a different method. A removed or changed tool is refused (#415).
- `cat` and `grep` no longer fail after a patch of a version that you did not read.
- When a reused provider connection closes before any response, Vis sends the request again at once. It no longer shows a provider retry.
- Evals: a task without seed files no longer fails before the agent starts.
- Evals: a context overflow now fails the trial. Before, the trial had no score.

## [v0.3.2] - 2026-10-22

### Changed
- A new extension installation compiles its Python bytecode into the embedded Python cache. Workers then import the extension without a compile, also from a read-only directory (#407).
- The AWS Lambda example image holds the Parakeet speech-to-text model and precompiled Python bytecode. Its worker saves a changed home folder within 15 s, and only after a change.

### Fixed
- A gateway that a native client starts uses the home folder of that client. A container user without a home folder in its user database no longer gets a gateway that fails on a read-only directory.

## [v0.3.1] - 2026-10-22

### Fixed
- Extensions in a read-only environment, such as a container image, load again. A failed readiness stamp no longer fails their preparation.
- The AWS Lambda example image lets the Lambda user read its prepared extensions.

## [v0.3.0] - 2026-10-22

### Added
- The `examples/aws-lambda/` example runs the native gateway and the web app on AWS Lambda, with S3 state and worker handoff. Its image installs the newest Vis release and the language, graphify, memory and Spel extensions.
- The Companion draws Mermaid diagrams and copies them as images.
- A subagent stops at its first 429 answer, and the parent chooses the next route.

### Changed
- Sessions start faster: extension workers and contexts start in parallel, deny globs no longer walk the tree, and stamped environments skip uv checks (#396, #407).
- Projects prepare their extensions at the first session, not at load (#407).
- Prompt caching, fast mode and watchdogs come from svar 0.7.212.

### Fixed
- Extensions load from a read-only directory, such as a container image, when a sync prepared them before.
- On iOS Safari, the header stays at the top when the keyboard opens or closes, and a tapped field gets focus without a page jump.
- A settings reload keeps unrelated sandboxes (#408).
- Drafts again refuse roots under literal deny paths (#396).
- Hang reports keep virtual threads.
- The Companion centers the header logo, keeps the machine strip on the session header line and shows a list setting's label once.

## [v0.2.54] - 2026-10-22

### Added
- You can export a session as a snapshot and restore it, also on another machine. The SDK and the gateway can pin session models, run and fork sessions, and list models with their prices and limits (#405).
- Extensions get the session API through the host (#405).
- Chats accept ZIP archives. The Companion shows the Markdown and CSV entries of an archive.
- `patch` accepts exact-text edits, and edits address lines by file version.
- `ls` pages long listings.
- `vis-agent web` connects each browser to its own gateway (#397).
- Extensions can load glob entries and read `project_root` (#399).
- The Companion has Siri and Shortcuts actions, a new automation editor and list pickers for root folders and request methods.
- The Companion shows machines as a segmented switch, with the unread news count and age on each tab.

### Changed
- Prompt caching is better for Codex and other providers, and one-shot CLI runs send a shorter prompt.
- Provider warnings go to the logs as JSON lines, with less noise (#403).
- The container image uses Node.js 24.22.1 LTS, and npm packages with audit advisories are updated.
- Session settings in the Companion no longer repeat the session title under the heading.

### Fixed
- A failed provider call names its cause and route (#401, #402, #403).
- A provider model's `api_style` is read correctly (#404).
- Settings of a nested extension project load (#399).
- Repeated `vis-agent web` launches stay on one machine (#397).
- Snapshot restore, child waits and restored session order are more reliable (#405).
- Shell commands work on hosts without `/dev/ptmx`.
- Files written below gitignored index roots are found.
- The Companion focuses the signed-out provider in settings (#406), and releases the iOS audio session after dictation.

## [v0.2.53] - 2026-10-19

### Added
- Extensions can declare toolchain grants with `vis.Grant`. Vis checks each grant and gives it only to the processes of that extension, not to the agent (#394).
- The Companion project folder sheet has one location field for a path or a filter. A name that no folder has creates a new project folder.

### Changed
- A provider status check no longer loads every Python extension first (#395).
- The gateway prepares the extension catalogs of known projects at startup, so the first session in a project starts sooner (#396).

### Fixed
- The jail follows a link to a granted path, such as the SDKMAN `current` link of a JDK (#394).

## [v0.2.52] - 2026-10-18

### Added
- A subagent can ask its parent for files, and the parent can grant write, read-only or deny access. A grant never goes past the parent's own access.
- Every client gets an `extensions.reloaded` event after a reload, and the Companion then refreshes its provider list (#393).
- `read_session` shows where a forked session comes from.
- The Companion PDF viewer scrolls and zooms like a native reader, and turns pages with a sideways swipe or the arrow keys.

### Changed
- `/reload` loads only the extensions that changed. Use `/reload --all` for a full reload (#393).
- After a reload, the router checks only the providers that changed (#393).
- Only a leader starts subagents. A subagent gets a handoff of its parent and uses the model of the parent turn.
- The Companion turns PDF pages without a wait, and the swipe back to the list feels like iOS.

### Fixed
- The Companion form and Settings sheets stay still when the keyboard opens.
- A client that attaches to a running turn sees its current progress.
- A fork of a running turn gets its name, shows as forked in the outline and does not count copied turns in usage.
- A filed session shows its new name at once after a rename.
- Sharing an artifact in the Companion no longer makes the header grow.

## [v0.2.51] - 2026-10-16

### Fixed
- The Companion desktop and web app share only the file, so apps such as Telegram receive the video, not only its name.
- `ls` lists a directory that no search has indexed with a bounded walk, without a new index or watcher. FFF is at 0.12.14.

## [v0.2.50] - 2026-10-16

### Added
- A form shows which session asks and the title of its parent session (#392).
- A form from a subagent also opens in its parent and in each session above it, up to the leader (#392). One answer closes it in every session.

### Changed
- vis-lang-interface is at 2.11.2, vis-lang-python at 1.11.4 and vis-lang-clojure at 1.15.5 (#389).
- Groups sort by their newest activity, like sessions.

### Fixed
- The TUI and the Companion cut long session titles in the form origin line with "…" (#392).
- The TUI opens a forwarded form in the leader tab (#392).
- A REPL that starts correctly no longer shows as stopped (#389).
- Shared Python packages are checked against the declared version ranges, so a project no longer installs its pins again at each load (#391).
- The Companion keeps the reading position when earlier steps load during a scroll.
- Group bands no longer jump when you delete or archive a group.

## [v0.2.49] - 2026-10-16

### Fixed
- `--full-trace-json-stream` sends only the new text of each reasoning and content frame. A long trace is about ten times smaller.
- A release now points the README and documentation installer links to the new version.

## [v0.2.48] - 2026-10-16

### Added
- A leader can extend, resume and hand off the budget of a subagent (#388).
- A ping to a subagent continues it like `council.resume`.
- Session cost shows the session's own cost, the subagent cost and the total.

### Changed
- `com.blockether/fff` is at 0.12.13. A small rescan no longer waits for other scans to finish.
- Context projections and token counts are reused, and ready Python catalogs load without locks.

### Fixed
- File index rescans no longer time out on machines with few CPU cores.
- A busy Python block stops at its time limit and shows its progress live.
- The CPU limit counts the whole worker process tree.
- A subagent keeps its resume state after a refused budget request (#388).
- Attachments keep their source links outside report delivery.
- Session stats headings in the Companion match their sections.
## [v0.2.47] - 2026-10-15

### Added
- The Python SDK installs the engine release that matches its version. `install()` does this on
  request. Without an installed Vis, the SDK downloads the matching release.
- The sessions list has an Archive all action (#387).
- Diagnostics show hung turns and virtual threads (#385).

### Changed
- `com.blockether/fff` is at 0.12.12. Its walk over ignored files costs less (#385).
- The Companion dependencies are updated for audit findings.
- Many guides are shorter, and their configuration and native build details are correct.

### Fixed
- File index rescans no longer stop turns (#384, #385).
- You can safely retry session creation in the Companion (#384).
- In the Companion, a running turn stays running after a session switch. A live turn that
  ended during an earlier visit opens again.
- Session lists show created and forked sessions at once.
- The sessions list reads its data again after an archive (#387).
- A fork of a session with a running turn shows that turn as cancelled.
- After you stop a turn, its queued messages leave the queue at once.
- A microphone press during dictation finishes the dictation.
- The Companion shows TTS voices only after the speech model is ready.
- Subagents follow the session setting of the leader.
- Evaluations download Vis when the CLI is missing.
- Development web and desktop builds print less output (#386).
- The TUI compiles without reflection warnings.

## [v0.2.46] - 2026-10-14

### Changed
- Activity search stores at most 4096 characters of plain text for each tool call. One store
  held 5.8 GB of search text before. Older stores are rewritten once when they open.
- Each iteration keeps one copy of its Activity rows, not two. Turns with many iterations read
  their history in two queries.

### Fixed
- `vis-agent python` applies the `python.tls_strict` setting (#383).
- Links in an HTML attachment open outside the Companion frame (#382).
- Extension hooks from before `/reload` call the reloaded extension. Before, they failed until
  the session closed.
- A failed speech model install names each source and its error.
- Idle sandbox stops and errors that the caller receives no longer show as gateway warnings.

## [v0.2.45] - 2026-10-14

### Fixed
- The v0.2.44 release build stopped on a reflection warning in the Python environment lookup, so
  v0.2.44 was not published. This release ships all v0.2.44 changes, including the
  `litellm==1.103.1` pin of the `vis-agent` SDK.

## [v0.2.44] - 2026-10-14

### Added
- A project that installs with `vis-agent python --shared uv sync` can prepare its extensions in
  the same shared packages. A broken `.venv` no longer stops those extensions (#378).
- Extensions can read the project's `python.environment` with `vis.python_environment()`. The `py`
  tools then run tests and the REPL in that environment (#379).
- Speech packs ship the Kyutai Pocket voice clips in their own pack. Each Pocket voice now sounds
  like Pocket, not like a copy of a Piper voice.

### Changed
- The `vis-agent` SDK pins `litellm==1.103.1`. Some corporate Artifactory mirrors serve only this
  build, so the SDK now installs behind them.

### Fixed
- Python workers no longer create a `.venv` in a project environment that uv then refuses (#377).
- `Setting.value()` of a project extension reads `vis.yml` also outside a turn, for example in a
  background thread (#380).
- A repeated tool error shows only once in the activity (#376).
- Window styling of the desktop app no longer changes the web app (#381).
- Live views clean up only the blocks that they own.

## [v0.2.43] - 2026-10-13

### Added
- You can attach HEIC and HEIF photos, such as iPhone photos, from the terminal, the Companion app
  and `attach`. Vis keeps the original file and sends a PNG to the model.
- A generic HEIF file is stored as `image/heif`, and an HEVC-coded file as `image/heic`. Camera
  `.HIF` files attach too.
- You can attach AVIF images (`image/avif`) and HEIF files with AV1, H.264, JPEG or uncompressed
  pictures. Vis sends them to the model as PNG.
- In the Companion app, ↑ in the message box shows your previous message in the session, and ↓
  goes forward again to your draft, like the terminal app (#372).
- `is_vision_supported` on a model in the configuration, or
  `ProviderModel(is_vision_supported=...)` in a provider extension, tells Vis if that model reads
  images. `true` sends attached pictures to a model that the catalog does not know. `false` sends
  a text description of each picture.
- `write_task` writes a Vis task for Harbor, and `run_tasks` runs a folder of tasks and returns
  the job folder. `artifacts` keeps workspace files, such as the call record of a mock extension,
  in the trial folder. `filesystem_roots` registers filesystem roots for the trial.
- The Evaluations guide shows each step from an empty folder to a score, and how a mock extension
  replaces your real extension in a task. The Evaluations API page shows each example in Python
  first.
- `vis-agent desktop` and `vis-agent update` copy the macOS app to `/Applications`, so Launchpad,
  Spotlight and the Dock open the new version. Set `VIS_APPLICATIONS_DIR` to change the folder, or
  set it empty to stop the copy.
- `vis-agent doctor` reports each `vis-agent` in the project `.venv` or the shared packages that
  differs from the SDK bundled with Vis, and names the fix (#375).

### Changed
- The configuration keys `is_tool_call` and `is_image_input` are now `is_tool_calls_supported` and
  `is_vision_supported`. The `ProviderModel` arguments have the same new names. The old names
  still work. When both are set, the new name wins.
- The SDK always installs Harbor 0.24.0, and needs Python 3.12 or later. The `vis-agent[harbor]`
  extra is removed.
- The e2e tasks keep the call records of their mock extensions as trial artifacts.
- Vis pins vis-lang-clojure 1.15.3. `clj.repl_eval` no longer hangs in delimiter repair.

### Removed
- The model key `is_vision` is no longer accepted in the configuration. Vis never read it. Use
  `is_vision_supported` instead.

### Fixed
- The model keys `is_reasoning` and `is_parallel_tool_calls` in the configuration now reach the
  model router. Before, Vis accepted them but did not use them.
- The Harbor host environment accepts relative task and job folders. Before, the verifier wrote
  no reward and every trial failed.
- Settings show the inherited extension settings of each scope (#373).
- Skill discovery skips dependencies and ignored nested projects (#374).
- The Companion app never saves a machine without its gateway token.
- A finished goal no longer stays in the context of later turns, and a goal status change keeps
  the cached system prompt.

## [v0.2.42] - 2026-10-13

### Fixed
- `round_summary` counts only the task folders of a dataset, which have a `task.toml`. Before,
  a cache folder such as `.pytest_cache` in `e2e/` stopped the summary with `FileNotFoundError`.

## [v0.2.41] - 2026-10-13

### Added
- `read_tasks` reads the tasks of a Harbor dataset as `HarborTask` objects, with their
  instructions and time limits.
- A round summary keeps the agent time limit of each task in `agent_limits`. `diagnose` uses
  them when you give no limits.

### Changed
- `e2e/` holds the Vis tasks as native Harbor task folders. Run them with `harbor run --path e2e`
  and the SDK agent. The scenario compiler and the `e2e/vis_harbor` project are removed.
- The SDK holds the Harbor agent `blockether.vis.evals.agent:VisAgent`, the host environment, the
  grader, the task check and the judge. Install them with `vis-agent[harbor]`.
- The Harbor agent needs a provider and a model. Without `source` or `native_bin`, it runs the
  installed `vis-agent` CLI.
- `read_leaderboard` and `/v1/evals/leaderboard` need `package` and `name`. They have no
  Terminal-Bench default.

### Fixed
- `round_summary` reads one e2e job folder. It names the dataset from the Harbor results, not
  with a fixed Terminal-Bench name.

## [v0.2.40] - 2026-10-13

### Added
- The SDK module `blockether.vis.evals` scores and diagnoses Terminal-Bench rounds from standard
  Harbor files: `round_summary`, `bench_report`, `diagnose`, `agent_limits` and the label
  functions `save_label` and `load_labels`.
- `compare_cases` compares two runs case by case, with a paired 95% interval and a McNemar test
  for each route.
- `agreement`, `kappa_advice` and `stage_agreement` check automatic causes and judge stages
  against human labels. `save_stage_label` keeps a person's stage of a trial.
- `read_leaderboard` and `standing` place a round on a Harbor Hub board.
- `task_attempts` and `repeat_stats` give pass@k, pass^k and the unstable tasks of repeated
  attempts.
- `python -m vis_harbor.judge` names the failure stage of each failed scenario trial with the Vis
  agent and the `harbor analyze` prompt.
- The gateway serves the evaluation functions under `/v1/evals`, and `GatewayClient` calls them.
- The manual has the Evaluations and Evaluations API pages.

### Changed
- An agent failure outcome is `agent_error:<type>`, and its failure cause is `agent_errors`.

### Removed
- The `evals` project extension. Use the SDK functions and the `vis_harbor` commands in `e2e/`.

### Fixed
- The 95% interval of a paired change stays between -100 and 100 points. Before, a large change
  gave an interval below -100 points.
- `round_summary` scores a trial without an ATIF trajectory. It reads the model from
  `agent_info.model_info` and the output tokens from `agent_result` in `result.json`.
- The Companion app ramps its steps again after a display mode change, and its header logo is
  larger.

## [v0.2.39] - 2026-10-12

### Added
- `evals.run(dataset, ...)` starts a paid `scenarios` or `terminal-bench` run. Without `ids`, a
  scenarios run includes every scenario.
- `evals.watch(run_id)` follows a run in a live view with counters and one row for each finished
  trial. The run continues when you stop the view.
- `evals.capture(session_id, turn)` drafts an e2e scenario from a session turn.
- `python -m vis_harbor.check` checks a Harbor task with the `harbor check` rubric and the Vis agent.
- Extensions read sessions with `vis.read_session` and `vis.list_sessions`. They also attach files
  with `vis.attach` and read attachments.
- `--tools` and `VIS_TOOLS` turn off single tools for a session. You can change the tools of a
  session when it resumes and while it runs.
- A setting can run an `on_change` hook when its value changes (#369).
- Attachments accept Word documents and the `m4a` type aliases. The TUI accepts dropped Word
  documents.

### Changed
- `evals.run` replaces `evals.run_scenarios` and `evals.run_bench`.
- `Stat.set` and `Steps.set` of a live view require the label, as the View schema does.

### Fixed
- A turn that ends with a provider error, such as an exhausted quota, exits with code 1. The Harbor
  agent records it as an infrastructure error, not as a wrong answer.
- The SDK test hosts replace an appended live item, as the engine does.
- The TUI and the Companion app fold `vis-paste` blocks in delivered queued messages.
- The Companion app keeps a recording closed after its live view ends.

## [v0.2.38] - 2026-10-12

### Added
- `vis-agent --trajectory PATH` writes a run as an ATIF trajectory, the format that Harbor tools
  read. It records each function call with its arguments, result and step cost, and the work of
  Council children.
- The Python SDK module `blockether.vis.evals` reads trajectories and Harbor jobs, summarizes
  trials, seals benchmark rounds and compares two rounds with the McNemar test.
- The evals extension runs the e2e scenarios as one Harbor 0.24.0 job and grades each trial from
  its trajectory.
- `council.run`, `council.wait`, `council.cancel` and `council.ask` run subagents and collect their
  answers.
- `vis-agent tui` and one-shot runs accept `--no-global`, `--no-project`, `--vanilla` and
  `--extensions` for a new session. The session keeps this choice when it resumes. Providers and
  sign-in always load.
- `bin/install-vis-agent` selects the optional `tui`, `web` and `desktop` parts with `--components`
  or `VIS_COMPONENTS`. Later updates keep the selection.
- Local VibeVoice ONNX engines speak and recognize speech. Each voice plays a sample before the
  model download. Parakeet and Piper stay the defaults.
- The D3 decision models `d3-edge` and `d3-lite` from vLLM Semantic Router answer `choice`,
  `score` and `noul` questions with up to 16,384 tokens each. Their FP32 text bundles use memory
  that grows linearly with the question length (#366).
- D3 Edge and Lite have training checkpoints. Local and gateway training jobs fine-tune them fully or
  with LoRA, and export the result with the same FP32 D3 export.
- Shell steps show as terminal blocks with the command, its output and an outcome line.
- The TUI deletes the current session with `C-x Delete`.
- The TUI shows attachments, also those of Activity rows, as cards with an Open button.
- The Companion app deletes or archives a Shift-selected batch of sessions in one step.
- The Companion app has its own calendar and time field.
- The TUI keeps `/goal` text in the input history, so the up arrow recalls it (#360).
- `ls` lists gitignored entries with `is_ignored=True`.
- The sandbox pre-imports `dataclasses` and `inspect` (#358).

### Changed
- Decision 2.0 Eos accepts questions of up to 16,384 tokens and Kai up to 8,192 tokens, instead of
  2,048. The new FP32 bundles run attention in blocks, so memory grows linearly with the question
  length (#366).
- A Council team can have up to 128 children, and 16 can run at the same time, instead of 32 and 8.
  The iteration budget of a child is 64 by default and at most 600, instead of 32 and 200.
- Council room wake is Off, Active in the last hour (the default) or Always. Room settings stay
  hidden until the machine joins a room.
- The Terminal-Bench harness moved to the curated-terminal-benchmark repository. The evals
  extension finds it through `VIS_TERMINAL_BENCH`.
- The TUI Settings show Theme under General View.
- The TUI Activity band stays fast in turns with thousands of calls (#357).
- The project uses vis-lang-clojure 1.15.1.

### Fixed
- One-shot runs write errors to stderr and keep provider errors canonical (#351, #355).
- A fork stays in the group of its source session, and Council explains why it refuses (#350).
- The sandbox writes large values to spill files and names the dependents that it loses. It deletes
  snapshot and spill files with their session (#347).
- Bulk deletes and pytest runs pass the sandbox scan cap (#362).
- A sandbox that starts while a cleanup runs keeps its guest modules.
- A copied project reuses its synced extension packages (#352).
- A shared sync warns when it re-points an editable project (#353).
- A reload names the scope and folder of each extension and the scanned folders (#348, #365).
- Extensions send model properties and `str` text (#367).
- `/reload` shows as a summary, not as a raw step (#363).
- The prompt says that `sh.type` adds Enter (#349).
- Vis prices responses at the rates that the provider declares (#356).
- Resumed sessions stay in their saved folder, and new sessions start in the project folder (#364).
- An empty group deletes without the question about its sessions (#361).
- The gateway keeps running iteration frames in its replay ring, and fails orphaned subagents when
  it starts.
- Provider fleet answers keep the last sign-in status.
- The native image has no reflective calls that fail at run time.
- The TUI draws the user rail on a queued message that you send now (#354), focuses the project rail
  on a mouse press (#359) and opens a new session in the project of its source session.
- The TUI draws images with Kitty graphics in iTerm2 3.6 and later, so iTerm2 3.7 does not ask
  before each image.
- The Companion app keeps live views when events arrive before the snapshot, keeps scoped settings
  still on a slow gateway and keeps a finished turn on screen when the next turn starts.
- The Companion app keeps HITL answers, paste and the keyboard steady, wraps long banner text and
  accepts pairing links with spaces.
- Shell rows write the home directory as `~`.

## [v0.2.37] - 2026-10-09

### Added
- `bin/install-vis-agent` installs an exact release with `--version`, and `--sha256` pins the
  hash of the `vis-agent` command. Installs and updates check every download against the
  `SHA256SUMS` of its release (#332).
- `vis-agent --json-schema` validates the output of a one-shot run against a JSON Schema (#344).
- `vis-agent providers status` accepts `--json` and exits with an authentication status (#342).
- `vis-agent python uv sync` accepts `--check` and `--dry-run` (#340).
- A goal objective can have up to 44000 characters.

### Changed
- The Add actions of the TUI Settings are buttons in their section headers (#335, #338).
- The TUI session settings show one thinking control (#334).
- Foundation extensions are not in the settings list (#337).
- The TUI shows fast mode only in Codex sessions (#333).
- The TUI shows session status labels in uppercase (#331).
- The project uses vis-lang-python 1.10.0.

### Fixed
- Dialogs use the screen background of the theme (#336, #341).
- A focused empty or loading Settings section shows its state below its header.
- Selected settings values stay legible (#339).
- The TUI shows delivered queued messages as user messages (#330).
- A continued one-shot session keeps its `--toggles` (#345).
- Clients can sign in to managed providers that use `auth_fn` (#328).
- Presentation sections are inset under their row (#329).
- Links open on the Windows host under WSL (#327).
- Vis stays usable when extension package preparation fails, and extension sync keeps its
  ownership records.
- Sandbox draft policy comes from the project settings.
- The picker shows a late search answer, and Settings keep selected marks on the bar.

## [v0.2.36] - 2026-10-08

### Added
- Claude Haiku 5.5 is available as a model.
- Decision models with an `openai/<id>` name use the OpenAI Decisions API with an API key.
- `vis-agent web` accepts `--pair` and `--advertise`, as `vis-agent gateway start --pair` does.

### Changed
- The TUI draws only the glyphs that opencode draws, so more terminals show it correctly.
- The project uses vis-lang-interface 2.11.0 and vis-lang-clojure 1.15.0. A Clojure REPL and its
  bridge process stay alive when the Python sandbox restarts.

### Fixed
- The session snapshot saves `re.Match` values, so they come back after a sandbox restart.
- The gateway logs why it stops a session sandbox.
- `grep` fails on a missing path instead of a search in its parent. Its errors name the grep
  tool and the file index.
- On an insecure web page, the app explains why the microphone is blocked and names the Chrome
  origin flag.
- Settings read each setting id in one key spelling and read project extension settings. Setting
  descriptions can have up to 300 characters (#322, #323, #326).
- An extension setting reads a bare string as a list with one item (#324).
- The TUI keeps the agent name on live bubble updates (#325).

## [v0.2.35] - 2026-10-07

### Changed
- The TUI Settings start with Theme. Code mode, Compact mode and Simplified thinking modes are at
  the end of General, in a View subsection. They are global settings only.
- Simplified thinking modes is a global setting. Groups, projects and sessions cannot change it.

### Fixed
- In the app, the settings sheet no longer jumps when you open a machine. The sections show when
  the machine settings are ready.
## [v0.2.34] - 2026-10-07

### Changed
- macOS release assets are notarized in the background, so the macOS release job is faster.

### Fixed
- The TUI uses the balanced reasoning level when the session and the settings do not set one.
  An old value in the local TUI config no longer shows first.
- In the TUI and the app, a step that only thinks shows a "THINKING" row. The row becomes the
  step digest, so the thinking text no longer shows outside the digest for a moment.
- The app fits a picture plate to the shape of the picture.

## [v0.2.33] - 2026-10-06

### Added
- The session list shows the newest messages of the selected session beside it. The message
  pane renders Markdown and justifies its lines, in the app and the TUI.
- The companion has a transcript outline. Use it to jump to a message (#316).
- You can choose a simplified thinking mode or an exact level, and set the default level for
  each provider. You can also turn the Claude thinking summary off.
- The TUI footer shows the shortcuts inside the reasoning chip (`C-x r`) and the thinking chip
  (`C-x x`). Click the thinking chip to turn the summary on or off.
- The TUI and the app show a notice while a provider makes you wait.
- `vis-agent desktop` starts a local gateway when you need one (#307).
- Automations are in Settings, as a step wizard. Add one with the `+` in the band header.
- The TUI draws every Mermaid diagram type in the theme colours.
- The queue has "Send it now" and "Send all now" text buttons, and the TUI has queue send
  keys. "Send all now" shows only for two or more messages. A marked row's button reads "Unsend".
- The session picker shows the location of each session.
- In the TUI sidebar, fold and unfold rows with the arrow keys.
- In the TUI project sidebar, ← folds a row and → unfolds it, as in Settings.

### Changed
- Settings put machine settings in six sections. Each section and band starts folded, and
  rows can nest at any depth.
- Activity sections start closed and show one row for each command. A summary shows a shell
  command with its exit code.
- The memory overlay shows as a dot until you click it.
- On narrow screens, the companion hides the outline rail over text.
- The session picker and the dropdowns open faster.
- Vis keeps the provider cache warm during long tools.

### Removed
- The Plan before coding setting.

### Fixed
- The launcher installs updates without the GitHub API (#309).
- `--gateway` works the same for desktop, TUI and web, and starts no local gateway (#307).
- Footers show the project default model, and a default change reaches every project (#311).
- The TUI reads Subagents and the default for each session (#311).
- The Python SDK passes standard type checks (#313, #314, #315).
- Small result types and dotted imports survive a sandbox restart (#317).
- Roots with `search: false` work when the jail is off.
- Child processes no longer get the inherited `NODE_OPTIONS`.
- Hidden Claude thinking no longer stops a turn.
- The TUI draws a Mermaid fence only when it is closed, and reads subgraphs (#319).
- The TUI paints one session selection and a styled scope row (#320).
- The thinking level updates after a Settings change.
- Justified text no longer moves when you switch sessions.
- Live views stay closed until you click them when you open a session.
- The TUI shows printed pictures and files below their step.
- Text bodies in Activity line up with the code column.
- The TUI paints the attachment Remove button as a primary action.
- Activity text and Markdown line up with the code words in the TUI and the app.
- Remove in the TUI attachment list is a normal button, not dim text.

## [v0.2.31] - 2026-10-05

### Added
- An extension package can keep a bundled skill out of settings. In `[tool.vis] skills`,
  write the entry as a table, for example `{ path = "skills/browser", settings = false }`.
  The skill then has no switch of its own and follows its extension's Auto, On or Off
  choice. The Extension Center accepts the table form. A package that uses it needs
  `vis-agent>=0.2.31`.
- You can send a queued message into the running turn. Mark messages with "→ Send now" in
  the queue header or with "→" on a row. The turn takes them as user input at its next
  step, in queue order. By default, a queued message still waits for the end of the turn.
- Each published beta puts the Python SDK that it bundles on PyPI as a development
  release. `vis-agent==<version>` then installs the same SDK code as the beta.

### Changed
- Settings show the packaged skills of an extension last, under a Skills label, and show
  each extension name once.
- Settings reload extensions with one header button and show the result as header text.
- The Responses heading is gone from settings, and its setting is now Code mode.
- Activity shows `fold_session` as a Folded steps row.
- Mid-turn notes follow the language of your message more consistently. The
  reply-language rules no longer name a language.

### Removed
- The unused `resource_stop` sandbox verb. Stop a background shell with `sh.stop()`.

### Fixed
- Extension results keep working after the sandbox restarts (#317).
- The companion loads the earlier steps of a long turn before it shows the session, so the
  content above does not move. Pictures from those steps show as images again, in the
  companion and the TUI, not as bare links.
- The companion no longer shows an empty band around a wide picture that you sent.
- A release publishes its Python SDK to PyPI again. The publication reads the SDK version
  from `VIS_VERSION`.

## [v0.2.30] - 2026-10-05

### Added
- The TUI colors Python code blocks and `python` fences with a built-in
  highlighter for keywords, definitions, types, strings, numbers and comments.
- When a Python block does not parse because a quote or bracket does not
  balance, Vis repairs it with parinferish and runs the repaired code if Python
  accepts it. The block's output starts with a note that names Python's error
  and each fix, and the block is marked as repaired. When the repair cannot make
  the block parse, the error lists the quotes and brackets that are wrong.
- `vis-agent web` opens Vis in your browser. It starts the gateway when needed, and
  the gateway serves the web app itself, so you do not need Node.js. Release and beta
  builds include the web app, and `vis-agent update` installs it with the native
  runtime. On the dev track, the command builds the web app with npm when it is
  missing or out of date, and a gateway that is already running serves the new build
  without a restart. `--host` and `--port` choose the gateway: the command uses the
  gateway at that address, or starts it there. A release or beta installation without
  the web app, such as one updated by an older `vis-agent`, downloads the copy
  published with its build the first time you run the command.
- Beta builds include the desktop app. Each beta release lists installers for macOS,
  Windows and Linux, and `vis-agent desktop --track beta` opens the newest beta's app.
  `vis-agent update --track beta` refreshes an installed beta app with the engine. Beta
  and stable apps are cached separately, so opening one track keeps the other's app.
- Vis supports the Decision 2.0 Eos 0.8B decision model from vLLM Semantic Router as
  `decision2.0-eos-0.8b`. It makes choice, score and yes/no decisions on inputs of up to
  2,048 tokens, and it has no action head. The shared assets release has its FP32 ONNX
  bundle and its training checkpoint. Version 0.2.0 of the vis-decisions extension trains
  it and exports new bundles.
- Vis supports the Decision 2.0 Kai 0.6B decision model from vLLM Semantic Router as
  `decision2.0-kai-0.6b`. Like Eos, it makes choice, score and yes/no decisions on inputs
  of up to 2,048 tokens, and it has no action head. Five-level score answers use the fixed
  offsets from its publisher, as its upstream runtime does. The shared assets release has
  its FP32 ONNX bundle and its training checkpoint. Version 0.3.0 of the vis-decisions
  extension trains it and exports new bundles.
- Automations run a prompt on a schedule or when a signed webhook arrives. Create and
  edit them in the companion's Automations screen, in the TUI Automations view or with
  the `automations` tool. Each automation has its own pause control.
- Council rooms connect your machines through the companion relay. Give each machine a
  name in Settings, connect one machine to several room relays, and delete a machine
  together with the rooms that it owns.
- Settings can differ for each project, group and session. The settings screens review
  and apply a batch of typed changes, and the Python SDK applies the same batches with
  `patch_settings`.
- `Agent.run` in the Python SDK accepts `response_model` and returns a validated
  structured result. When an answer does not validate, Vis sends the errors back to the
  model and asks again.
- Extensions can call session tools through `vis.tools`. Vis prepares and isolates
  extensions for each project, and before hooks get a preview of each patch.
- Extension Center shows Vis Official badges, author tags and download counts, and it
  filters extensions by tag and by official status.
- In compact mode, the TUI and the companion fold the steps between two progress notes
  into one digest row. The row shows the step time, the live views and what the steps
  did.
- Session search opens on your recent sessions, and you can limit it to one project or
  group. Projects can be renamed and moved from their menus.
- Turn footers show the output tokens per second.
- Vis supports Claude 5.5 on the Vis providers that offer it, and GPT-6.1 Sol.
- Vis supports the GLiNER2.5 small, multi and multi-Decide models and the trainable
  GLiNER2.5 Decide 1B model. Laya and GLiNER training shows step progress and resumes
  from a partial checkpoint (#297).
- The TUI has sidebar keymaps, compact sidebar dialogs and a full-session fork in the
  C-x menu. The companion can share clips.
- XLSX attachments open in your spreadsheet app.

### Changed
- Documentation is easier to find. `apropos()` also matches documentation pages
  and skills by their title, opening paragraph, headings and the problems listed
  under `When to use`, and searches ignore case. Tools and functions are still
  matched by name only. When `doc(name)` finds nothing, it lists the handles whose
  name or outline contains that text. Every feature guide now opens with a
  `When to use` section that links each problem to the part of the page that
  solves it.
- `apropos()` also matches a hyphenated guide name written as words, so `human input`
  finds `human-input`. Guide openings now use the terms readers search for, such as
  slash commands, daemon, systemd, pip, ONNX and OpenAI.
- The gateway serves attachments with a sandboxing content security policy, so an
  uploaded HTML or SVG file cannot run scripts with the web app's access.
- The gateway formats Python code for the TUI and the companion with a built-in
  formatter that lays out code the way `ruff format` does. Code with formatter
  suppression comments such as `fmt: off` is shown as written. Vis no longer
  bundles the native ruff library, which makes the native binary smaller.
- `grep` recovers from two common search mistakes. A regular expression that
  does not compile only because of a stray character, such as the `(` in
  `(defn foo`, now runs with that character escaped, and the result shows the
  pattern that ran. A plain-text query that looks like a regular expression,
  such as `^foo` or `foo.*bar`, and finds nothing now runs once more as a
  regular expression. Before, the first stopped with a syntax error and the
  second returned no matches.
- Every provider lists its models in the same order: current flagship models
  first, then premium, mid-size and fast models, then the previous generation.
  Dated snapshots, previews and aliases come last, and models Vis does not rank
  keep the order you configured. When you have not chosen a default or fallback
  model for a provider, Vis uses the first model in this order, its best one.
  Z.ai providers list GLM-5.3 Flash first. OpenCode Go no longer lists models
  that its catalog no longer offers, such as Kimi K2.5 and GLM-5.
- Model lists no longer offer stealth models, such as OpenCode Go's Omen Alpha,
  preview models, such as Gemini 3.1 Pro Preview, or outdated models. A model is
  outdated when its family has a newer version, such as GLM-4.7 or MiniMax M2.5,
  when it is a dated Claude snapshot, such as `claude-haiku-4-5-20251001`, or
  when its provider marks it as deprecated. Ollama and LM Studio still list every
  model they serve. When Vis refreshes a provider's models, it also removes these
  models from the list it saved for that provider. OpenCode Go now includes MiMo
  V2.6 Pro and MiMo V2.6 Flash in its built-in list, and the Alibaba Coding Plan
  and OpenRouter presets start with current models.
- On a phone, the companion's Activity band abbreviates its counts to `mut`,
  `obs` and `ext`, such as `3 mut · 9 obs · 1 ext`, so they fit on one line.
  Wider screens still show `mutations`, `observations` and `external actions`.
- Automations are always available. The Allow automations switch and its global and
  scoped run gates are removed. Each automation keeps its own pause control.
- Syntax checks and repairs of edited Clojure and Python files run in the language
  extensions `vis-lang-clojure` and `vis-lang-python`.
- The agent writes short progress notes while it works. By default, it writes prose in
  Simplified Technical English, in the language of your latest message (#303).
- The soft context budget depends on the model family.
- Settings are grouped by category, and the advanced JSON editors are removed.
- The TUI and the companion sort sessions by the last message that you sent, not by the
  last time that you opened them.
- Model lists also hide outdated models.

### Fixed
- Decision 2.0 models now read the complete question. Before, the tokenizer cut the state,
  the instructions and each option to 512 tokens, so a longer question got an answer from
  incomplete text. A question above the 2,048-token limit now fails with `input-too-long`.
- A GitHub workflow watch now follows a newer run that replaces the watched
  run and answers with that run's result. Before, the watch stopped with a
  superseded result, and the newer run had to be found and watched separately.
  A newer run still queued behind the watched run no longer ends the watch
  early, skipped runs never take over, and a run cancelled for newer work hands
  over to that work instead of reporting a cancellation.
- A Python block that sleeps past its time limit now stops with a timeout and
  keeps its session's Python state. Before, a long `time.sleep` or
  `asyncio.sleep` could not be interrupted, so Vis shut down the session's
  Python and ended the turn. A block that sleeps for a fixed number of seconds,
  such as `await asyncio.sleep(420)`, now gets enough time to finish.
- A Python block that is still waiting in native code when it reaches its time
  limit, for example in `select.select`, no longer ends the turn. Vis restarts
  Python, restores the imports, functions, classes and small values saved from
  earlier blocks, and tells the model that the block reached its normal time
  limit, which never applies to extension calls. Before, Vis shut down the
  session's Python and ended the turn.
- The companion and the TUI session lists mark a session as stopped when its
  newest turn failed and you have not read it yet, for example after Python was
  shut down. Before, the session only showed as new.
- The companion no longer shows Activity as running after its step has failed,
  been interrupted or finished, or after the turn has ended. Calls left running
  are shown as failed when the step failed and as cancelled otherwise. Before,
  the Activity band could keep counting `1 running` under a failed step.
- The companion shows `(interrupted)` beside CODE for a stopped execution
  instead of adding a separate Interrupted result band beneath its code.
- A record returned by an extension tool can be passed back to a tool whose
  parameter is annotated with that dataclass, also after the extension is
  reloaded. The tool receives an instance of its own class, rebuilt from the
  record's fields, and a dataclass created in the sandbox works the same way.
  Before, the tool received the record as text or as a dict, so an `isinstance`
  check failed with a `TypeError`.
- `vis-agent tui` starts a gateway reliably when none is running, including a
  slow first start with `--jvm`. It waits while the gateway it started is still
  starting, and after 15 seconds it prints the path of the gateway's boot log.
  If the gateway exits before it is ready, the command stops at once and shows
  the last lines of the boot log. Before, `vis-agent tui` gave up after 15
  seconds, or 60 seconds with `--jvm`, with an error that did not say why, and
  the gateway that finished starting afterwards shut down because no client was
  connected (#290).
- Each `extra_body` request option reaches the provider once. For a custom
  OpenAI Responses provider whose Python extension sets a model's `reasoning`
  options, the request now has one `reasoning` object with both the model's
  `summary` and the effort of the selected reasoning level. An `extra_body`
  value in `vis.yml` replaces the provider preset's default for the same
  option. Before, the request could contain the same option twice, and the
  provider could apply either value (#291).
- Shift+Enter starts a new line in a TUI message on macOS and Linux. Vis asks the
  terminal to report Shift+Enter, so Ghostty, kitty, iTerm2, WezTerm, Alacritty,
  foot, xterm, Konsole and Windows Terminal, also with WSL, need no setup, and tmux
  needs `set -g extended-keys on`. Alt+Enter still starts a new line, for example in
  GNOME Terminal, which sends Shift+Enter as a plain Enter. Before, Shift+Enter sent
  the message or typed characters such as `13;2u` into it, and Windows Terminal kept
  Alt+Enter for full screen, so it had no key for a new line.
- Sandbox variables survive a sandbox restart, and Vis no longer restarts the sandbox at
  each turn (#305).
- An extension's slash command runs in the session where you typed it (#301).
- Project extension settings show in their project, and a reload from Settings shows the
  extensions that did not load (#302).
- GitHub Copilot models get their real limits before Vis sizes the context budget
  (#304).
- The web app works over plain HTTP (#299).
- Commands that use only the host start without loading extensions (#300).
- A turn recovers when the provider stops an answer at its output limit or drops the
  stream (#296).
- GLiNER uploads use the correct size limits, and decision models report their input
  token limits (#294, #295).
- Vis asks you to sign in again when a provider rejects the refresh token.
- Activity no longer loses rows or text.
- The companion and the TUI have many layout and speed fixes.

## [v0.2.29] - 2026-09-25

The v0.2.27 and v0.2.28 tags were not published. This release includes the
Laya decision features described under v0.2.27.

### Added
- Choose the pinned GLiNER2.5 base or GLiNER2.5-Decide model alongside Laya for
  typed questions through the same gateway and Python SDK. Model scores are
  diagnostic; they do not authorize autonomous actions.
- Download each complete FP32 model and training checkpoint with the built-in CLI.
  The `assets-pack` release includes offline CPython 3.12 training dependencies
  for macOS ARM64 and Linux x86-64 without changing the speech assets.
- Fine-tune, evaluate, export and publish either GLiNER model from the full
  Python SDK, or start an isolated offline training job on the gateway. Choose
  models and install training dependencies explicitly; inference does not fetch
  weights, download wheels or activate a trained version automatically.

### Fixed
- Reject incomplete model assets and cross-family training resumes instead of
  substituting another checkpoint or changing an active alias.

## [v0.2.27] - 2026-09-24

### Added
- Ask typed `choice`, `score` and `noul` decision questions with action probabilities
  through the gateway or Python SDK. Select pinned Laya or your own uploaded model
  by reference or an explicit alias.
- Download the pinned FP32 model, full training checkpoint and offline CPython 3.12
  training wheels with `vis-agent decisions models download --training`. The
  `assets-pack` release retains the existing speech assets.
- Fine-tune, evaluate, export and stream-upload decision models from the Python
  SDK, then activate an alias to use them through the gateway.

### Fixed
- Accept model uploads in the native gateway and return a client error for
  invalid archives instead of closing the upload connection.

## [v0.2.26] - 2026-09-23

### Added
- Let Python extensions ask the SDK for the session’s active workspace root with
  `vis.workspace_root()`. It follows drafts and never mistakes the gateway’s process
  directory for the project. Outside Vis, it uses the caller’s working directory.

## [v0.2.25] - 2026-09-23

### Added
- Archive sessions and groups, browse archived sessions on demand, and keep archived conversations
  read-only. Star sessions in the terminal and move sessions between project groups in the companion.
- Select GPT-6 Sol and Luna through the updated Svar provider catalog.

### Fixed
- Use the serving model's actual input budget throughout context reading, folding and saved usage,
  including independent input limits and the space reserved for a reply. Calibrate estimates against
  measured provider input without counting cached tokens twice.
- Keep tokenizer selection and measured context folding working in native builds, including Unicode
  text, declared encodings and unknown-model fallbacks.
- Isolate concurrent Python Activity calls, keep traversal exhaustion recoverable, and resolve Python
  tool paths relative to the session. Expose literal parameter defaults in SDK contracts.
- Keep read Activities concise while opening the requested file range. Show complete live logs and
  preserve terminal history-page boundaries while scrolling.
- Improve companion session-list transitions, Markdown layout, menus, pairing and live-session links.
  Prefer loopback gateway addresses on the host.
- Sign and notarize macOS native packages, including embedded Python, and verify the online
  notarization ticket for command-line executables before publication.

## [v0.2.24] - 2026-09-23

This version was not published. Its changes are included in v0.2.25.

## [v0.2.23] - 2026-09-22

### Fixed
- Find out when a newer Vis is already running: after an update that leaves the gateway on a newer
  release than the client in front of you, the terminal says so once per run, the TUI raises a
  header notice and `vis-agent gateway status` names both releases. Your session keeps working,
  because both halves still speak the same protocol; run `vis-agent update` on the side behind.
- The companion's pull-to-search band stays off the glass while you swipe back out of a session.

## [v0.2.22] - 2026-09-22

### Added
- Read a session once and it is read everywhere: unread lives in the gateway now, not on each
  device, so a session you open in the terminal stops being new on your phone, and reinstalling the
  app no longer brings every old answer back as unread.
- See what the whole fleet is doing from the terminal's project rail: the running, waiting and
  unread counts come from the gateway instead of the tabs this terminal happens to have open, so a
  project no longer looks idle while another machine works in it. The session navigator marks a
  session that was interrupted with an answer you have not read as stopped.
- Add a project without a dialog in the way: **+** opens a field on the rail itself, completes
  directory paths from the machine the gateway runs on, and files the path when you press Enter.
- Reach a model your provider released after this build: adding a provider, a finished sign-in and a
  status recheck merge the vendor's live model list into your configuration. New models are
  appended; nothing you already configured is reordered or dropped. OpenCode Go arrives with its
  current catalog, `deepseek-v4.1-flash` included.
- Tell groups and sessions apart in a project: a session you file into a group leaves the plain
  session list instead of standing in both, and each set is headed once the project has a group. A
  search still answers one list, with the filed sessions in it.
- Ask for GLM-5.3-FlashX on any Z.ai surface — the fast serving lane of GLM-5.3-Flash.
- Declare `version: latest` for an extension in `vis.yml` instead of pinning a version by hand.
- Start dictating without the first clip waiting: the transcription model loads once the gateway is
  up, and the recognizer is reused from one clip to the next.

### Fixed
- Sign in to a provider that authenticates with a plain API key — OpenCode Go, OpenRouter, Z.ai
  or Alibaba: the app and the terminal now ask for the key, instead of refusing the sign-in with
  a message about a missing headless authentication flow.
- Add a provider without waiting on the ones you already have: the answer no longer probes every
  configured provider for authentication and quota before it can show you the key field.
- Badge new answers on sessions you filed into a group, however far down the project they sit.
- Recolour a group and every one of its rows follows at once, instead of rows read earlier keeping
  the old colour beside a band that already wears the new one.
- Keep a row's menu open while something else on the page scrolls: a transcript following its own
  end no longer closes the menu you just opened.
- Open a menu and it stands on the control it came from, keeps that anchor where the space is
  tight, and belongs to the row it ends.
- Pick a model for one session in that session's pane, instead of in a dialog centred over the
  whole app that dimmed the list beside it.
- Add a provider inside Providers: the presets open as a band of the panel, one offer to a line,
  without a sheet over the settings dialog.
- Read what deleting a group does from its two answers: each stands behind its own icon — the
  project folder for the answer that keeps the sessions, the bin for the one that does not — with
  no sentence repeating the title.
- Read a project's sets at a glance: "Groups" and "Sessions" are ruled strips over their rows, and
  a session title sits at the body scale under the names that head it.
- Swipe back to the session list on iOS with the system gesture.
- Follow a long run: live-view labels are trimmed so a head and its steps keep their band, and RUN
  and LIVE stay whole beside a long run name.
- Tell a failed Python worker from a provider outage — the terminal names what actually failed.
- Read plain words when a gateway stops or an extension installs, instead of the raw wire map, and
  see two extensions that share a version on their own lines.
- Find the documentation catalog's sort control where you left it: it keeps to the search line at
  any width, and every dropdown chevron looks the same in every browser.
## [v0.2.17] - 2026-09-21

### Added
- Read a diagram instead of its source: a fenced `mermaid` block in a message is drawn as a
  flowchart, both in the app and in the terminal. A diagram neither surface can lay out stays a
  plain code block.

### Fixed
- Stop the app reconnecting over and over when you come back to it: ordinary requests now wait
  behind a four-per-gateway cap so the live session stream keeps its socket, a candidate address
  gets five seconds instead of the whole request budget, an address that stays silent backs off
  until it is worth another try — and is tried again at once when the network returns — and the
  sweeps that run on resume run at most once per gap.
- Press a session row anywhere and the whole row lights up, instead of the press stopping at the
  disclosure chevron and the row reading as half selected.
- Read a session row's menu the right way up: the three-dot trigger no longer lies on its side.
- Reach a project's **+** without stretching your thumb: the button that starts a session now
  stands with the header's other controls, immediately before the pager.
- Trust a `grep` page you continued: `offset` belongs to the query it came from, so carrying it
  onto a different search no longer skips hits that search does have.

## [v0.2.16] - 2026-09-21

### Fixed
- File a session under a group again: filing answered "cannot reach the gateway" because the
  browser refused the request before it ever left the app. A group now also holds the sessions
  that sit outside the page you are looking at, a row and its band carry the group's colour, and
  a sheet opened over a raised keyboard lifts above it so its name field stays visible.
- Know when a `grep` page starts past the end of the results: the answer says so instead of
  reporting that nothing matched.
- Run `vis-agent upgrade` and it updates: the spelling is an alias of `update`, instead of falling
  through to a model turn that answers the word while nothing is updated.

## [v0.2.15] - 2026-09-21

### Added
- Leave a session with a swipe on iOS: swipe in from the left edge of a session screen and the app
  takes you back to the session list.

### Fixed
- Read a live view on a narrow phone screen again: a table stays inside the screen instead of
  running past its edge.
- Get a clear error for a path your operating system cannot use: reading or patching a file whose
  name is too long, or carries a stray NUL byte, now fails naming that argument instead of ending
  the step with an unexplained crash.
- Reach a project's session groups from the Python SDK: the gateway client now has methods for
  listing, creating, renaming, reordering and deleting groups, and for filing a session under one.

## [v0.2.14] - 2026-09-20

### Added
- Give a confined extension child the exact paths it needs: `vis.jailed_shell(...)` now takes
  `allow_read_write` and `unix_connect`, so a language pack can hand its runtime the one
  rendezvous directory or socket it talks over instead of widening the whole jail.
- Group the sessions inside a project: name a group, give it a colour, and file sessions
  under it from the project menu in the app or the project sidebar in the terminal. In the
  app a row also carries **Move to...**, and you can drag a row onto a group's band. Start a
  session inside a group from the **+** on its band, or **＋ New session here** in the terminal
  menu, and it opens at the top of that group.
  Deleting a group asks what becomes of its sessions: keep them, ungrouped, or delete them
  with the group. A group also narrows Council, so its sessions talk to each other instead
  of to the whole project.
- Name the groups a live table folds by: declare them with `vis.table_group(...)` when you build
  the table, or with `view["jobs"].group(...)` while the work runs, to give a group a label, a
  tone and its place in the order, and to say whether it starts open. A group you never declare
  still works and follows the declared ones.

### Changed
- `vis.jailed_shell_session` is gone. Call `vis.jailed_shell(...)`, which reads the merged
  configuration at every spawn, so a confined child always follows the jail settings in force.

### Fixed
- Reach the network from a jailed tool again: the proxy address Vis hands confined children now
  carries a username and a password, which wget, pip, requests and Python's `urllib` need before
  they send credentials at all, and `fetch` in Node now uses the proxy too.

## [v0.2.13] - 2026-09-20

### Added
- Install an extension with one identifier: `vis-agent extension install owner/repository/folder`
  also takes a repository URL or an extension page URL, so a catalog page shows a single command.
  `--subdirectory` stays for sources outside the catalog.
- Open a file from a step: press a path a session read or patched and it opens in your editor on
  the machine that session runs on, limited to the files in that session's workspace.
- Fold a live table by its parents: the terminal and the app both show one head per parent,
  closed until you open it and counting its own rows.

### Changed
- A live table row names its group with `parent` instead of `branch`. Call
  `vis.table(...).upsert(row_id, cells, parent=...)`, or `view.row(row_id, cells, parent=...)`,
  and update any extension that passed `branch=`; the old name is gone.

### Fixed
- Ship the macOS desktop installer again: the release build keeps its Rust compile cache outside
  the directory the runner wipes, so the universal build finishes inside Pake's own time limit
  instead of timing out and holding back the whole release.
- Install a Python extension's dependencies on a jailed machine: the jail's proxy address now
  carries the empty password uv needs before it will use a proxy at all, so an install no longer
  fails with a name-resolution error.
- Keep the transcript steady in the app: every painted turn survives the handover to live
  streaming, your reading position holds when a turn settles, a cancelled turn keeps the work
  already on screen, and live table legs stay grouped under their parent head.
- Count the live sessions a project header shows: each Vis process mints its own journal producer
  identity instead of the one baked into the binary at build time, so sibling processes no longer
  read each other's journal lines as their own.
- Read the file-open route from the Python SDK: the gateway client now has a method for
  `POST /v1/sessions/:sid/fs/actions/open`.

## [v0.2.12] - 2026-09-20

### Fixed
- Read a session's alert from the Python SDK: the gateway client now has a method for
  `GET /v1/sessions/:sid/alert`, the route the desktop app reads a banner from.

## [v0.2.11] - 2026-09-20

### Added
- Serve a language from an extension. Vis no longer ships language tooling in the engine:
  `vis-lang-interface` owns the contract, and `vis-lang-clojure` and `vis-lang-python` provide
  formatting, linting, tests, the REPL, delimiter repair and syntax verdicts as ordinary
  extensions. A guide in the manual shows how to serve your own language from Python.
- Ask `grep` for one row per matching file with `is_files_only`, each with that file's hit count,
  and read the files a capped page has not shown you.
- Get the same ignore-aware walk as a flat list of paths with `ls(..., as_paths=True)`.
- Follow a recording with its timed transcript: the player lights the line being spoken and seeks
  to the line you press.
- Choose the build that runs with `vis-agent switch`, so you can try a published beta and restore
  the stable release without editing installation state by hand.
- See every toggle in the TUI: settings now come from the gateway's own catalog, so a toggle the
  engine or an extension registers appears in the terminal as well as the app.
- Read desktop alerts with the phone's words - the answer, or the question waiting on you.
- Open a session row's menu with a right-click in the desktop app.

### Fixed
- Search a directory with a regex the native prefilter cannot compile - lookaround, a
  backreference, an atomic group, `\K` - instead of answering zero hits.
- Run code and write files with drafts enabled while the OS jail is off. The guard refused every
  code block, draft-related or not, and the documentation described the same wrong rule.
- Repaint the whole TUI screen after resizing the terminal with a dialog open.
- Call MCP servers from the sandbox: documentation, hints and the `doc()` index named the wire
  tool instead of the `mcp_call` the sandbox binds.
- Reach the model with a result that nests a non-string key, such as an MCP server's JSON Schema.
- Play a recording inside the transcript card, with its transcription under it, and keep a delete
  confirmation at the row's own height.
- Open the desktop version you selected, and remove superseded desktop copies at launch.
- Read a goal in the same turn that set it.
- Declare the session alert route in the gateway contract, so the schema and the running router
  agree again.

### Changed
- Drafts are experimental: the toggle sits under Experimental and is off by default.
- Rewind is gone, with its slash commands, store and HTTP route.
- Transcription stops at an hour of audio and settles as unavailable past that cap, so one long
  recording no longer pins the speech worker for every later turn.
- Vis releases an idle session's Python worker after three minutes instead of fifteen.

## [v0.2.10] - 2026-09-18

Includes everything prepared for v0.2.9, whose native verification blocked publication.

## [v0.2.9] - 2026-09-18

### Added
- Choose the address a pairing link advertises, with `--advertise`, `VIS_GATEWAY_ADVERTISE` or the
  gateway configuration file, and offer the router this machine routes through as a last fallback so
  a port-forwarded phone can still reach Vis.
- Search the manual from the site header, and behind a magnifier on phones.
- Send desktop alerts from the macOS app.
- Deny read or write access to chosen paths in the Python sandbox jail (#263).
- Attach CSV files and files dropped on the composer, and read a CSV artifact as a table in the
  transcript (#261).
- Mark sessions the gateway stopped mid-turn, and group adjacent transcript failures under one band.
- Record where a local Python worker hung when Vis retires it.

### Fixed
- Answer `GET /v1/capabilities` even when a network interface refuses to describe itself, which left
  Linux clients unable to connect at all.
- Advertise only the bound host in a pairing link, so a phone is never handed an address the gateway
  does not answer on.
- Search live logs whose node id contains a slash, and count the input requests a run is waiting on,
  in both the app and the TUI.
- Show a live run as one band inside its message, with controls that stay reachable, and keep settled
  runs out of the artifacts gallery.
- Open Activity groups and steps predictably, fold nested sections with their run, number grouped
  runs and compact a clean lint result (#268, #270).
- Keep jail deny rules covering files created later, and run the JDK a call selects in every child
  process (#263, #264). An omitted `jail.enabled` now means the jail is off, and deny rules are
  allowed either way.
- Pin the typed-signature runtime the Python sandbox loads, so signatures keep working (#273).
- Wake an idle Council peer when a message pings it explicitly.
- Open the TUI when no provider is configured yet, keep ordered-list numbering across fenced steps,
  and keep a formatted block's source beside its result (#269).
- Report a failed patch as a parse error or as stale anchors, never one as the other (#265).
- Open provider sign-in and clicked links in the system browser, and refresh an installed desktop app
  during an update.
- Ask for microphone and camera permission in the macOS app.
- Keep a cancelled turn's code and partial answer in the conversation.

### Changed
- Sign in to GitHub Copilot through a single provider entry. The individual, business and enterprise
  choices are gone; Vis reads your seat plan from GitHub after you sign in.

## [v0.2.8] - 2026-09-16

### Fixed
- Keep folded context across requests, price the retained request prefix and always print fold receipts in prompt examples.
- Keep mobile paging controls pressable and stamp turns in en-GB.

### Changed
- Warn before failing when the macOS release builder takes a native job late, so a queued build still attaches its asset.

## [v0.2.7] - 2026-09-16

### Added
- Merge adjacent thinking blocks in the TUI when Python output is hidden.

### Fixed
- Keep session deletions in sync across the app, the TUI and every connected client.
- Keep project headers, paging controls, turn actions and the settings sheet usable on phones, with tighter composer, live view and response-control spacing.
- Await and store voice transcripts, cap recording waits and show transcription progress.
- Keep Python sandbox results faithful: opt-in result sequences survive, unknown record attributes are explained and sandbox SDK declarations are visible.
- Recover a session whose sandbox initialization was cancelled.
- Keep Activity List details behind disclosure, refuse empty view groups and clear a status when its detail is blank.
- Align turn headers between the app and the TUI, and isolate inline Kitty image placements.

### Changed
- Raise the pooled file-index budget for large workspaces and prune stale work from release caches in CI.

## [v0.2.6] - 2026-09-16

Includes the draft, session history, SDK and Activity improvements prepared for v0.2.5, whose native verification blocked publication.

### Fixed
- Use the canonical gateway handshake in native TUI verification.
- Isolate native release gateway checks from existing services and reject unhealthy startup.
- Restore mobile session startup by initializing syntax highlighting before loading language grammars.
- Keep project headers, session counts and pagination aligned on narrow screens and with larger fonts.

## [v0.2.5] - 2026-09-16

### Added
- Create and review isolated drafts across selected repositories, with synchronization and recovery for partial approval failures. Drafts remain off by default (#241, #242, #243).
- Manage owned subagents through Council and use searchable saved Python helpers across turns.
- Refer to staged images consistently in the Companion and TUI composers.
- Show turn numbers and timestamps consistently in the Companion and TUI.

### Fixed
- Reduce JVM gateway memory retention and redundant work during session loading, tool execution and process cleanup.
- Preserve Python coroutine and module execution semantics, generated result indexing, and project-local CLI environments (#240, #237, #226).
- Keep long-session scrolling and Activity, Result and Live View controls independent in the TUI (#244).
- Keep new sessions outside existing draft workspaces (#245) and remove extra padding around TUI composer attachments (#249).
- Recover sessions opened inside draft folders and refresh draft status after switching, approving or discarding drafts (#246, #247).
- Fix first-use startup of sandboxed Python tools and share runtime installation across concurrent startup requests.
- Make SDK cleanup and authentication tests wait for completed asynchronous work, and verify draft source protection on filesystems without copy-on-write support.
- Stop terminal transcript polling after leaving a Companion session, preventing late results from replacing the newly opened session.
- Put TUI Live View search beside the heading and preserve input padding (#250).

### Changed
- Update the embedded Python runtime to 0.5.20 for Linux and macOS. Windows runtime artifacts and desktop packaging remain disabled.
- Keep routine Activity summaries compact and retain detailed results, errors and execution timing.
- Merge successful patches to the same file into one chronological Activity preview without changing retained history or copy output.
- Use JSON Schema as the single source for portable data contracts across the engine and clients.

## [v0.2.3] - 2026-09-12

### Added
- Use the Python SDK's `Agent` with a project-local process or an existing gateway to follow progress and continue conversations with built-in Python tools.
- Follow tested Python, Java and Clojure SDK guides, including gateway connections and native-image packaging for JVM extensions.

### Fixed
- Continue running goals while tools make progress, and report completion, blockers, exhausted budgets and repeated empty replies separately.
- Show one Activity band for merged execution blocks, including all inline and retained operations in search, copy and export without losing independent history cursors (#212).
- Preserve `Path` and `Counter` class identity on their first use in embedded Python.
- Prevent pytest's fatal-signal handler from conflicting with the embedded JVM without skipping tests.
- Include the Python runtime and SDK resources in the published JVM library so standalone Java and Clojure clients can load it.

### Changed
- Keep mobile Activity pagination compact and make the documentation screenshot gallery easier to browse.

## [v0.2.2] - 2026-09-12

Includes the reliability and complete Activity-history fixes for #210, #211 and #212 prepared for v0.2.1, whose Linux verification blocked publication.

### Added
- See iOS, desktop and TUI screenshots in the README and browse full-size galleries in the documentation.

### Fixed
- Keep terminal colour and title controls out of paged shell logs, including sequences split at byte boundaries, without changing raw log retention or cursors.
- Provision pytest for project-runner regression tests in clean CI environments.
- Align adjacent Activity result tables in Companion and TUI.

### Changed
- Use readable repository paths for extension pages and repository slugs for extension version, update and rollback commands.

## [v0.2.1] - 2026-09-12

### Fixed
- Retry provider timeouts without interrupting backoff or leaving a cancellation watchdog behind (#210).
- Persist failed and interrupted turns, retain completed iterations, and pause goals with the concrete failure reason (#211).
- Retain complete Activity history without total row or byte limits. Browse bounded pages, search all operations, and copy or export the full history in Companion, TUI and the Python SDK. Preserve independent histories when forking sessions and reject incomplete exports (#212).

### Changed
- Require gateway protocol 13 so older clients cannot silently lose paged Activity history. Update the engine and clients together.

## [v0.2.0] - 2026-09-11

### Added
- SDK 0.1.69: typed, immutable extension catalogs and generated help derived from existing Symbol contracts; reusable contract assertions and a tested read/mutation recipe (#203).
- Verify and publish an SDK-only main commit through the protected Python publishing workflow without triggering a product release.

### Changed
- Apply consistent formatting to first-party source and Clojure configuration while preserving generated assets, upstream bundles and regression fixtures.

### Fixed
- Remove stale Clojure lint metadata and align cross-surface regression checks with formatted source.
- Use gateway-derived budget fields in session statistics test fixtures.

## [v0.1.61] - 2026-09-10

### Fixed
- Restore Python guest modules before worker startup when their staged directory was removed or the runtime home changed, fixing the native regression that blocked v0.1.60 (#185).
- Include the `python.tls_strict` configuration, shared sandbox/extension policy and runtime 0.5.9 prepared for v0.1.60.

## [v0.1.60] - 2026-09-10

### Added
- Configure `python.tls_strict` in user or project YAML for both sandbox execution and trusted Python extensions (#185). It defaults to `true`; `false` clears only strict X.509 checks while preserving certificate trust and hostname verification. Includes runtime 0.5.9, documentation and JVM/native worker regression coverage.

## [v0.1.59] - 2026-09-10

### Fixed
- Pin Svar 0.7.166: estimate Responses context from the prepared request, excluding discarded reasoning and including tool declarations and output-format schemas (#186). Provider usage remains authoritative.
- Pin Python runtime 0.5.8 to keep shared asynchronous clients on the same event loop.
- Normalize spacing between Companion trace blocks.
- Reset the execution budget after extension calls return (#187).
- Avoid Companion input reflow during draft corrections.

## [v0.1.58] - 2026-09-10

### Fixed
- Copy TUI text through the controlling terminal or Windows `clip.exe`, including Unicode; keep native bubble-copy and drag-selection regressions separate from double-click line selection.
- Verify native editable packages in their upstream `uv` project environments and run the development guide's tests through that environment.
- Persist TUI themes in the runtime user's home, apply the configured package index to `uv`, and restore the per-launch JVM override.

## [v0.1.57] - 2026-09-10

### Fixed
- Align the extension installation regression with upstream `uv` configuration and project environments, resolving the source verification failure that blocked v0.1.56.
- Include the WSL clipboard and native runtime fixes prepared for v0.1.56.

## [v0.1.56] - 2026-09-10

### Added
- Configure the coding agent name through gateway settings.
- Track session goals and iteration budgets with shared client controls.
- Select stable, beta and development update tracks from the CLI.

### Fixed
- Send TUI clipboard sequences to the controlling terminal instead of the log, and copy Unicode through Windows `clip.exe` on WSL. Native PTY tests cover bubble copying and drag selections.
- Bundle `uv` with Python runtime 0.5.7, restore native Python workers and retain the Ubuntu 22.04 compatibility baseline.
- Restore native TUI resizing, syntax highlighting and attachment picking; keep model shortcuts responsive during gateway requests.
- Stabilize repository ordering in Companion and collapse tool error diagnostics by default.
- Preserve complete test failure diagnostics, refresh provider limits and notify Council requesters when replies omit explicit pings.

## [v0.1.55] - 2026-09-09

### Fixed
- Reactivate idle Council sessions after terminal transitions and preserve publications addressed to inactive peers.
- Retry silent gateway requests, persist timeout errors and stop turns after sandbox retirement.
- Align activity spacing in the TUI and companion and pause hidden draft subscriptions.
- Keep extension type documentation and early GitHub workflow watches reliable.
- Use official Ubuntu package sources for native sandbox test dependencies.

## [v0.1.54] - 2026-09-09

### Fixed
- Supersede older branch CI runs without cancelling tagged release verification.
- Keep mobile and desktop npm caches job-local and prune expired or oversized GitHub npm caches weekly.
- Run the documented editable-package native regression from its current guide.
- Reopen recorded live views from the TUI transcript.

### Changed
- Serve public documentation and the extension catalog from one site.

## [v0.1.53] - 2026-09-09

### Fixed
- Register native directory-listing calls and verify native file search in the release regression suite.
- Isolate Council execution context and preserve completed answers when persistence fails.
- Keep prepared Python environments valid after unrelated package updates and report stale tools after failed reloads.

## [v0.1.52] - 2026-09-09

### Fixed
- Validate release tag, version and main alignment before long-running CI while preserving every artifact and publication gate.
- Isolate the fork-baseline regression clock from background timers.

## [v0.1.51] - 2026-09-09

### Fixed
- Synchronize drafts before fast-forward approval and include the current main fixes in the native production release.

## [v0.1.50] - 2026-09-09

### Fixed
- Report compact, actionable tool errors and validate them independently of checkout path length.
- Correct draft handling, attachment metadata and companion activity spacing.
- Verify that cancellation leaves no empty answer bubble in the companion.
- Keep gateway project ordering stable during live updates.

## [v0.1.49] - 2026-09-09

### Fixed
- Pin the imported iOS distribution certificate for both archive signing and package export.

## [v0.1.48] - 2026-09-09

### Fixed
- Isolate the latest jail policy test from concurrent configuration readers.

## [v0.1.47] - 2026-09-09

### Fixed
- Resolve unpublished GitHub releases by ID before uploading or validating product assets.

## [v0.1.46] - 2026-09-09

### Fixed
- Reclaim trusted Python extensions that stay blocked after cancellation, while preserving healthy interpreter state and subsequent turns.
- Use Python runtime 0.5.6 to prevent lost termination signals during process and PTY startup.
- Keep cold JVM dependency preparation off the SDK stdio protocol.
- Preserve edits made at the draft fork timestamp and isolate cached test permission policies.
- Allow the complete native release workflow to inspect its macOS runner pickup.
- Resolve Council groups from persisted repositories for sessions without an explicit UI project.

## [v0.1.45] - 2026-09-08

### Changed
- Install complete stable native engine and TUI bundles by default; JVM development is explicit.
- Gate production publication on full CI, native integration tests and all 15 required desktop, mobile, engine, TUI and installer assets.
- Use Python runtime 0.5.5 with verified native platform archives and isolated worker execution.
- Preserve published release tags and update the rolling installer only after complete stable publication.

### Fixed
- Provision native Python before network-guarded tests on clean runners.
- Verify worker cancellation, native gateway startup and SDK HTTP/stdio integration.
- Correct companion code and jump-to-latest contrast and keyboard access.
- Exclude hidden worktrees from test discovery and preserve vetoed draft discards.
## [v0.1.44] - 2026-09-08

### Changed
- chore(release): v0.1.44
- fix(ui): restore trace insets and nest results under code
- fix(python): isolate trusted extensions from model workers
- perf(gateway): defer speech engine loading
- fix(grep): confine filename matches to requested paths
- perf(grep): default context to 3 lines and add read budget guidance
- perf(gateway): defer Clojure test runner loading
- fix(python): scope host callers to their worker connection
- fix(ui): order execution bands and remove left rails
- feat(speech): log correlated synthesis and model loading
- perf(gateway): isolate SQLite temp and defer tokenizers
- fix(ci): share the isolated home across Clojure JVMs
- feat(python): compact tool results and lean session reads
- fix(python): fail pytest runs that exit without test reports
- fix(tui): show results before code and activity
- fix(companion): refresh response controls after reconnect
- fix(python): use runtime 0.5.2 for jailed native workers
- fix(python): close reload-stale workers between turns
- perf(gateway): defer Clojure formatter loading
- fix(tui): align execution disclosures and fill band padding
- fix(companion): correct OAuth flow types
- chore: checkpoint UI and live-view changes
- fix(companion): correct send and keyboard activation timing
- fix(companion): open MCP sign-in tab inside the tap
- chore(deps): upgrade svar to 0.7.162
- fix(companion): keep refreshing MCP rows until the reconnect lands
- feat(companion): open MCP sign-in directly from the row
- fix(python): prepare uv extensions only through explicit sync
- fix(gateway): require newline before accepting journal terminal
- fix(ui): align execution rails and collapse activity by default
- chore(release): record companion build 5487
- test(companion): allow the MCP rows' own swipe verbs in settings
- fix(shell): kill TERM-resistant children after the launcher exits
- docs(ui): highlight Python and show interactive terminal captures
- feat(python): support indexed dependencies and locked uv projects
- perf(gateway): settle a finished turn from the journal's tail in hydrate!
- perf(mcp): back off connects to a server that awaits sign-in
- perf(config): re-parse a dotenv file only when its stamp moves
- perf(gateway): hold keychain answers for a minute instead of forking per read
- perf(db): leave Hikari's leak detector off unless a property arms it
- fix(docs): align prose and improve installation layout
- fix(testing): skip generated copies and initialize shell tests
- chore(tui): upgrade Lanterna to 3.1.5-vis.50
- docs(site): simplify guides and improve mobile tables
- feat(activity): unify client groups and align execution text
- feat(companion): match MCP servers panel to provider rows
- perf(shell): sample a waited shell's cost once per wait
- refactor(environment): remove unused inspection tools
- fix(companion): clear completed project removal state
- chore(release): record companion build 5468
- feat(companion): join Activity with execution bands
- docs: restructure docs site and PyPI README for newcomers
- fix(desktop): keep only macOS on self-hosted runners
- fix(ios): register OAuth callbacks in existing projects
- chore(release): record companion build 5463
- fix(companion): align thinking and code bands
- fix(oauth): use paired transport without VPN prompts
- fix(context): compact pending input and recover resumed overflows
- fix(oauth): allow confirmed VPN gateway connections
- fix(presentation): redact secrets at public view boundaries
- chore(release): record companion build 5457
- fix(activity): present python object fields, not transport envelopes
- fix(activity): hide Python transport envelopes
- fix(desktop): install Linux AppImage desktop helpers
- docs(audit): record runtime 0.5.1 pin
- fix(python): recover dead workers with runtime 0.5.1
- fix(desktop): collect normalized Linux package names
- feat(auth): receive OAuth callbacks on native clients
- fix(tui): decode live-view patch operations from gateway
- fix(tui): open attachment links from assistant replies
- fix(desktop): target Linux and universal macOS
- release: update release notes for v0.1.43

### Package changes

#### com.blockether/vis
- chore(release): v0.1.44 (d015ea65c)
- fix(ui): restore trace insets and nest results under code (331a00415)
- fix(python): isolate trusted extensions from model workers (fba0254d8)
- perf(gateway): defer speech engine loading (a44e35506)
- fix(grep): confine filename matches to requested paths (bfb0551d7)
- perf(grep): default context to 3 lines and add read budget guidance (b33b2c5c1)
- perf(gateway): defer Clojure test runner loading (4e67363bf)
- fix(python): scope host callers to their worker connection (1e3dc5837)
- fix(ui): order execution bands and remove left rails (a3c1f1e05)
- feat(speech): log correlated synthesis and model loading (fde0b44e3)
- perf(gateway): isolate SQLite temp and defer tokenizers (d2382c5bc)
- fix(ci): share the isolated home across Clojure JVMs (191dbca98)
- feat(python): compact tool results and lean session reads (76bf5f0de)
- fix(python): fail pytest runs that exit without test reports (7fb046dc8)
- fix(tui): show results before code and activity (9f1a68a4e)
- fix(companion): refresh response controls after reconnect (a5a37bb0a)
- fix(python): use runtime 0.5.2 for jailed native workers (dea035d93)
- fix(python): close reload-stale workers between turns (4c2226140)
- perf(gateway): defer Clojure formatter loading (e802ef20b)
- fix(tui): align execution disclosures and fill band padding (99e12bd4f)
- fix(companion): correct OAuth flow types (d462f126e)
- chore: checkpoint UI and live-view changes (817fcb8da)
- fix(companion): correct send and keyboard activation timing (a5175bab3)
- fix(companion): open MCP sign-in tab inside the tap (fb59002da)
- chore(deps): upgrade svar to 0.7.162 (de13598de)
- fix(companion): keep refreshing MCP rows until the reconnect lands (17d5e3223)
- feat(companion): open MCP sign-in directly from the row (55b6372d9)
- fix(python): prepare uv extensions only through explicit sync (0613e01d1)
- fix(gateway): require newline before accepting journal terminal (1554f1a51)
- fix(ui): align execution rails and collapse activity by default (132d7592c)
- chore(release): record companion build 5487 (5609bda18)
- test(companion): allow the MCP rows' own swipe verbs in settings (599dfd9ac)
- fix(shell): kill TERM-resistant children after the launcher exits (23df1586f)
- docs(ui): highlight Python and show interactive terminal captures (8ae4ffaa8)
- feat(python): support indexed dependencies and locked uv projects (d940a681d)
- perf(gateway): settle a finished turn from the journal's tail in hydrate! (ea021e3a2)
- perf(mcp): back off connects to a server that awaits sign-in (252872cb4)
- perf(config): re-parse a dotenv file only when its stamp moves (2e3293799)
- perf(gateway): hold keychain answers for a minute instead of forking per read (2c433a078)
- perf(db): leave Hikari's leak detector off unless a property arms it (b0cef5769)
- fix(docs): align prose and improve installation layout (9ba9d2c0f)
- fix(testing): skip generated copies and initialize shell tests (5296e2832)
- chore(tui): upgrade Lanterna to 3.1.5-vis.50 (32757fc82)
- docs(site): simplify guides and improve mobile tables (3ac0f91ee)
- feat(activity): unify client groups and align execution text (775aebfca)
- feat(companion): match MCP servers panel to provider rows (07fbf574d)
- perf(shell): sample a waited shell's cost once per wait (8c13eba12)
- refactor(environment): remove unused inspection tools (a80c369e1)
- fix(companion): clear completed project removal state (926946175)
- chore(release): record companion build 5468 (b1326f195)
- feat(companion): join Activity with execution bands (063f89981)
- docs: restructure docs site and PyPI README for newcomers (dc8854054)
- fix(desktop): keep only macOS on self-hosted runners (9c2f39003)
- fix(ios): register OAuth callbacks in existing projects (c9f59212c)
- chore(release): record companion build 5463 (c67d5cbc7)
- fix(companion): align thinking and code bands (548183a79)
- fix(oauth): use paired transport without VPN prompts (97bd801a3)
- fix(context): compact pending input and recover resumed overflows (d855bac2e)
- fix(oauth): allow confirmed VPN gateway connections (de7f8a40b)
- fix(presentation): redact secrets at public view boundaries (da700762e)
- chore(release): record companion build 5457 (922c25278)
- fix(activity): present python object fields, not transport envelopes (b716429ab)
- fix(activity): hide Python transport envelopes (51c40f0fc)
- fix(desktop): install Linux AppImage desktop helpers (ca0f3c91c)
- docs(audit): record runtime 0.5.1 pin (1d4e8043d)
- fix(python): recover dead workers with runtime 0.5.1 (aef9b60f7)
- fix(desktop): collect normalized Linux package names (72c5c20ab)
- feat(auth): receive OAuth callbacks on native clients (5659d0ff6)
- fix(tui): decode live-view patch operations from gateway (a4e2aa774)
- fix(tui): open attachment links from assistant replies (fb233b8fd)
- fix(desktop): target Linux and universal macOS (169b38392)
- release: update release notes for v0.1.43 (51cf309d8)



### Fixed

- Preserve one execution and result per native tool call, including repeated programs;
  use Svar 0.7.164's single-source Responses stream handling (issue #173).
- Calibrate context pressure from measured provider usage and count only the new
  message tail. Report unavailable tool results as errors instead of empty successes.
- Keep successful results nested under code while errors and Activity remain visible
  in Companion and TUI. Place transcript forks on the assistant answer.

### Changed

- Cover cold gateway startup from the packaged AOT artifact without attaching to a
  running gateway.

## [v0.1.43] - 2026-09-07

### Changed
- chore(release): v0.1.43
- fix(ci): repair release validation fixtures
- feat(sdk): add reproducible verification checks
- refactor(python): merge path aliases into filesystem roots
- feat(python): register project path globals and align prompt
- feat: unify activity, SDK and authentication flows
- fix(companion): align session controls and reserve hover actions
- fix(tui): prevent idle typing and scrolling stalls
- fix(queue): resume TUI submissions after provider failures
- fix(code-band): turn CODE red on failure instead of naming the error
- fix(activity): Collapse every step by default and provide a chevron to expand it
- fix(companion): align verbosity with TUI model capabilities
- fix(tui): keep iteration prose on settled and restored turns
- fix(mcp): correct connection status and caller context
- fix(tui): set a step's words one space after its mark
- fix(gateway): preserve model verbosity capabilities
- feat(tui): enable typing stall diagnostics
- fix(tui): align iteration prose with the answer, outside the timeline
- fix(tui): close a failed call's error rows with a blank row
- fix(tui): omit absent chooser group headers
- feat(activity): fold CODE and RESULT like THINKING in both clients
- fix(tui): remove redundant empty MCP message
- fix(tui): enable native access in the JVM launcher
- chore(release): record companion build 5421
- fix(tui): explain gateway connection failures
- fix(tui): repaint settings during theme preview
- fix(companion): Expand Application by clicking anywhere in its header
- fix(tui): show theme choices in a transient grid
- feat(context): estimate linked repository guidance in metrics
- fix(gateway): retract liveness marker on turn terminal synchronously
- feat(activity): add rich symbol content and refine execution UI
- docs(agents): authorize commit and push for simple bug fixes
- fix(tui): infer bearer token for the default local gateway
- chore(deps): bump svar to 0.7.160
- fix(companion): pad queued turn rows
- fix(tui): explain MCP sign-in before saving
- fix(mcp): allow OAuth setup and preserve validation errors
- fix(companion): shrink queued remove mark
- fix(companion): compact queued remove control
- fix(companion): reduce queued row padding
- fix(companion): compact queued turn tray
- refactor(python): remove interpreter configuration override
- fix(context): publish fold counts without printed receipts
- fix(gateway): publish cancelled-turn terminal events from interrupted workers
- fix(context): refresh fold telemetry and record executed folds
- refactor(core): finish engine and TUI cleanup
- feat(sdk): unify Python clients and interaction contracts
- refactor(companion): drop duplicate limits from session health
- chore(release): record companion build 5397
- fix(companion): keep outline icons unfilled
- chore(release): record companion build 5395
- Merge remote-tracking branch 'origin/main'
- ci(macos): route trusted builds to self-hosted runner
- fix(clojure): honor project runners and isolate shadow tests
- feat(metrics): show persisted session health in app metrics
- fix(gh): archive log snapshots with window_lines
- chore(deps): bump svar to 0.7.159 for cancel-safe Responses WebSockets
- fix(companion): Reopen only the transcript displayed when the app terminated
- test(core): upgrade Lazytest and synchronize Python regressions
- test(tui): make terminal reply draining deterministic
- fix(gateway): run local speech without an AI session
- docs(docs): remove completed implementation plan
- fix(gateway): complete native Jetty set registrations
- fix(gateway): register Jetty path sets for native startup
- fix(gateway): register the native startup collection constructor
- ci(release): expose native gateway startup failures
- fix(cli): prepare the package directory before confining workers
- chore(release): v0.1.42
- refactor(cli): consolidate Python workers in the runtime
- fix(companion): preserve touch-opened dialogs
- ci(build): move macOS jobs to GitHub-hosted runners
- fix(clojure): format file-leading and trailing whitespace
- feat(housekeeping): sweep stale Python runtime versions
- refactor(core): group internal namespaces by domain
- feat(clojure): keep exactly one blank line between top-level forms
- build(sandbox): consume Python runtime v0.4.1
- feat(cli): support recursive extension namespaces
- fix(companion): Match the diagnostics header height
- fix(companion): compact the diagnostics panel
- docs(cli): close resolved issues after release
- fix(cli): load introspection in Python workers
- fix(companion): Shrink queued message remove buttons
- fix(cli): bind Python extension file metadata
- fix(companion): fill starred session marks
- fix(tui): route vis-agent tui to terminal client
- docs(docs): point quick start at vis-agent TUI
- chore(release): record companion build 5358
- fix(cli): use an absolute JVM classpath so --jvm runs from any directory
- feat(companion): make drawing rail collapsible
- refactor(gateway): fold the provider limits cache into the host
- feat(jail): isolate Python execution in native worker
- fix(companion): refine mobile drawing rail
- fix(gateway): clear Anthropic status after OAuth
- fix(companion): move drawing tools into side rail
- fix(gateway): fall back after provider quota exhaustion
- fix(companion): use icons and frame zoom controls
- fix(companion): move drawing check into pencil slot
- feat(companion): use JetBrains Mono throughout
- chore(release): record companion build 5347
- fix(companion): let the sessions list scroll under the home indicator
- feat(companion): Present phone pairing methods as alternatives, not sequential steps
- feat(companion): pair through one field on a three-step page
- fix(companion): Pin parked sessions within their project and retain the list header
- fix(tui): support WSL2 PipeWire recording
- fix(gateway): enforce snake_case diagnostic codes
- fix(jail): allow unrestricted shell working directories
- feat(companion): Provide Pake desktop installers and hide Scan QR on desktop
- fix(cli): isolate embedded pytest runtime
- fix(companion): Remove the row's Fork action; retain forking from a turn
- feat(companion): Support forking from a session row or a specific turn
- fix(companion): Reduce the fork menu to two choices
- fix(companion): Limit the fit sheet height to the space below the notch
- fix(cli): serialize embedded pytest runs
- fix(companion): move the list toggle off the app bar, read the Mac host natively
- feat(companion): add the desktop conversation sidebar
- fix(companion): align and collapse the desktop sidebar
- feat(companion): Split the desktop layout into a session sidebar and transcript
- fix(companion): Use circular icon buttons for desktop row actions, outside the row columns
- fix(ci): prepare git dependencies on the pinned JDK
- feat(companion): Use the prose font for session titles
- build(jail): pin the released confinement runtime
- refactor(jail): state the policy in Vis, let the runtime enforce it
- refactor(sandbox): remove unused Python :fs/access checks
- refactor(providers): fold the limits namespaces into their providers
- refactor(providers): fold the provider packs into core and retire extensions/
- refactor(languages): fold the Clojure and Python packs into core
- refactor(persistance): fold the SQLite backend into core
- refactor(cli): remove obsolete search extension
- feat(cli): add GPT-6 Astra Codex model
- test(ci): align retired feature checks
- refactor(companion): remove obsolete terminal artifact bridge
- test(core): trim redundant coverage and cap suite heap
- test(cli): remove redundant schema validation cases
- test(cli): remove duplicated Python runtime coverage
- docs(audit): refresh dependency inventory
- refactor(contract): remove aggregate and trim source commentary
- refactor(contract): validate config only with JSON Schema
- fix(companion): Expand diagnostics by clicking anywhere in its header
- refactor(contract): make JSON Schema the sole contract
- chore(release): record companion build 5306
- fix(companion): stop blurring the composer as the app backgrounds
- feat(tui): Provide a standalone app with built-in speech
- fix(engine): keep image descriptions on the foreground provider
- fix(companion): set diagnostics facts at the dialog detail size
- fix(companion): Collapse the diagnostics panel under its header
- refactor(companion): Present diagnostics as individual values instead of paragraphs
- feat(companion): add project swipe deletion
- fix(cli): require exact patch anchors
- refactor(gh): rebuild the gh extension on typed dataclasses
- chore(deps): bump svar to 0.7.152
- feat(companion): Collapse the Application column with its header chevron
- refactor(extensions): adopt uplink in .vis, drop python examples
- feat(python): object-first tool pattern docs and remote server example
- fix(gateway): preserve long Copilot turns
- fix(companion): remove divider before project plus
- fix(companion): compact project creation and deletion
- fix(companion): target copied session title events
- refactor(cli): remove Nippy and Ruff sandbox shims
- fix(gateway): scope session headers to the start of a provider request
- fix(gateway): reclaim cancelled Python workers
- fix(tui): fold tool source with receipt
- feat(gateway): add session-start provider header hooks
- fix(tui): label visible Python source
- fix(sandbox): pass the parent's resolved interpreter to its worker
- feat(providers): add Claude Fable 5.1 support
- fix(companion): move pull-to-search prompt into app bar
- fix(companion): move favorites to row lead
- fix(runtime): preserve Python extension result objects
- fix(companion): restore queued action gutter
- fix(companion): preserve partial output after cancellation
- chore(companion): record release entry for build 5275
- chore(companion): record release entries for builds 5209-5232
- chore(config): catalog the vis-python-runtime sibling root
- feat(sandbox): run a session's extensions in the same interpreter as its sandbox
- fix(shell): resolve the runtime library in the process that spawns
- revert(repo): take somebody else's working tree back out of my commit
- feat(sandbox): give each gateway session its own Python worker process
- refactor(sandbox): make the python child a worker, one per key
- fix(gateway): stop every turn a session is running, and keep the session
- perf(gateway): build a session when one is asked for, not four at boot
- fix(sandbox): warn on a crossed session only when it was not the caller's
- fix(extensions): bind the host only when there is an interpreter to bind
- perf(cli): remember the prep answer instead of asking on every command
- feat(extensions): give a trusted extension the filesystem through vis.fs
- fix(sandbox): authorize a host call against the caller the interpreter names
- build(lint): lint sandbox leases as their own form rather than let
- feat(sandbox): let the jail switch decide the guest's confinement
- fix(sandbox): preserve runtime bindings while initializing the environment
- refactor(sandbox): stop repairing the subprocess redirect CPython does itself
- refactor(sandbox): use CPython descriptor management in the sandbox
- fix(sandbox): start the interpreter once and let the second session wait
- fix(cli): provide a protected Python println
- fix(companion): keep stop control circular
- fix(companion): balance project header controls
- fix(tui): increase new-session plus contrast
- fix(companion): Make queued and send controls circular
- fix(companion): align thinking with user prose
- chore(cli): merge main into CPython migration
- feat(runtime): adopt native CPython process runtime
- fix(cli): protect Python output callables
- fix(theme): strengthen TokyoNight companion contrast
- feat(theme): add all TokyoNight styles
- refactor(cli): remove extension helper commands
- feat(cli): support object tool namespaces
- chore(repo): merge current main into CPython migration
- fix(tui): preserve prose beside the execution receipt list
- fix(engine): stop retrying exhausted output requests
- docs(providers): explain managed authentication setup
- fix(providers): authenticate managed providers on first use
- fix(tui): keep Python source visible
- fix(companion): Add a bottom border to the session list
- chore(repo): reformat Clojure sources with zprint
- refactor(tui): drop cinema MP4 export and the commit convention test
- refactor(python): drop the anydoc sandbox door
- test(ci): stop policing the merge commit GitHub builds for a pull request
- fix(sandbox): support package installation and import before prior initialization
- feat(python): fetch the embedded interpreter from its release archive

### Package changes

#### com.blockether/vis
- chore(release): v0.1.43 (05ba30e96)
- fix(ci): repair release validation fixtures (22d89ca90)
- feat(sdk): add reproducible verification checks (089b14c2a)
- refactor(python): merge path aliases into filesystem roots (c06fc943f)
- feat(python): register project path globals and align prompt (6720741f9)
- feat: unify activity, SDK and authentication flows (4f9b7a0d6)
- fix(companion): align session controls and reserve hover actions (00ba8d011)
- fix(tui): prevent idle typing and scrolling stalls (5032bb463)
- fix(queue): resume TUI submissions after provider failures (789527556)
- fix(code-band): turn CODE red on failure instead of naming the error (5011ec941)
- fix(activity): Collapse every step by default and provide a chevron to expand it (9615517c5)
- fix(companion): align verbosity with TUI model capabilities (70e90c3ea)
- fix(tui): keep iteration prose on settled and restored turns (023e801a3)
- fix(mcp): correct connection status and caller context (ec3a4ee87)
- fix(tui): set a step's words one space after its mark (9ecd559ac)
- fix(gateway): preserve model verbosity capabilities (a19b18c62)
- feat(tui): enable typing stall diagnostics (4ae9e185b)
- fix(tui): align iteration prose with the answer, outside the timeline (913f44a6c)
- fix(tui): close a failed call's error rows with a blank row (8ddafdd50)
- fix(tui): omit absent chooser group headers (cd6b9913f)
- feat(activity): fold CODE and RESULT like THINKING in both clients (085685aac)
- fix(tui): remove redundant empty MCP message (006106f46)
- fix(tui): enable native access in the JVM launcher (74c4f4049)
- chore(release): record companion build 5421 (cbeef0e69)
- fix(tui): explain gateway connection failures (9b5dd76ed)
- fix(tui): repaint settings during theme preview (b474a223c)
- fix(companion): Expand Application by clicking anywhere in its header (5ee698244)
- fix(tui): show theme choices in a transient grid (2b4c6fd33)
- feat(context): estimate linked repository guidance in metrics (83cfc111a)
- fix(gateway): retract liveness marker on turn terminal synchronously (f5300cc0f)
- feat(activity): add rich symbol content and refine execution UI (81532c9d0)
- docs(agents): authorize commit and push for simple bug fixes (57361e612)
- fix(tui): infer bearer token for the default local gateway (12112e7c6)
- chore(deps): bump svar to 0.7.160 (dab3fdf2b)
- fix(companion): pad queued turn rows (699a5bcb9)
- fix(tui): explain MCP sign-in before saving (ab69c1680)
- fix(mcp): allow OAuth setup and preserve validation errors (46c545ec3)
- fix(companion): shrink queued remove mark (8afb50222)
- fix(companion): compact queued remove control (5aee1261f)
- fix(companion): reduce queued row padding (1f311d759)
- fix(companion): compact queued turn tray (13e2b0109)
- refactor(python): remove interpreter configuration override (f5a823c57)
- fix(context): publish fold counts without printed receipts (cfc6bf22e)
- fix(gateway): publish cancelled-turn terminal events from interrupted workers (9110095df)
- fix(context): refresh fold telemetry and record executed folds (fe2069a5a)
- refactor(core): finish engine and TUI cleanup (5f66784d2)
- feat(sdk): unify Python clients and interaction contracts (186f0735e)
- refactor(companion): drop duplicate limits from session health (6ddca8647)
- chore(release): record companion build 5397 (c47e9fa98)
- fix(companion): keep outline icons unfilled (48d1b443c)
- chore(release): record companion build 5395 (271782cc9)
- Merge remote-tracking branch 'origin/main' (e4baada06)
- ci(macos): route trusted builds to self-hosted runner (a9e596247)
- fix(clojure): honor project runners and isolate shadow tests (30f564552)
- feat(metrics): show persisted session health in app metrics (2bdd91916)
- fix(gh): archive log snapshots with window_lines (b19464c01)
- chore(deps): bump svar to 0.7.159 for cancel-safe Responses WebSockets (4c69fad4f)
- fix(companion): Reopen only the transcript displayed when the app terminated (bfd128712)
- test(core): upgrade Lazytest and synchronize Python regressions (94942232c)
- test(tui): make terminal reply draining deterministic (c837419ee)
- fix(gateway): run local speech without an AI session (aa0baf83d)
- docs(docs): remove completed implementation plan (708c55afb)
- fix(gateway): complete native Jetty set registrations (2ebcef9f3)
- fix(gateway): register Jetty path sets for native startup (a69059ab2)
- fix(gateway): register the native startup collection constructor (c64210ea1)
- ci(release): expose native gateway startup failures (d44c297f3)
- fix(cli): prepare the package directory before confining workers (e3c571330)
- chore(release): v0.1.42 (e759d7040)
- refactor(cli): consolidate Python workers in the runtime (bae4c4862)
- fix(companion): preserve touch-opened dialogs (065108c42)
- ci(build): move macOS jobs to GitHub-hosted runners (1fb47ebec)
- fix(clojure): format file-leading and trailing whitespace (d66dbf0e8)
- feat(housekeeping): sweep stale Python runtime versions (123363d97)
- refactor(core): group internal namespaces by domain (e15c3ff8e)
- feat(clojure): keep exactly one blank line between top-level forms (a906f25af)
- build(sandbox): consume Python runtime v0.4.1 (e4aa77c77)
- feat(cli): support recursive extension namespaces (3c6fd7a58)
- fix(companion): Match the diagnostics header height (f24472a6d)
- fix(companion): compact the diagnostics panel (f9fc94ff2)
- docs(cli): close resolved issues after release (566e761dc)
- fix(cli): load introspection in Python workers (0eee0e98d)
- fix(companion): Shrink queued message remove buttons (4043869ee)
- fix(cli): bind Python extension file metadata (004c336ba)
- fix(companion): fill starred session marks (11c7e1eab)
- fix(tui): route vis-agent tui to terminal client (f5f7681c6)
- docs(docs): point quick start at vis-agent TUI (51cfa79d7)
- chore(release): record companion build 5358 (b3f38edf1)
- fix(cli): use an absolute JVM classpath so --jvm runs from any directory (630a7e52b)
- feat(companion): make drawing rail collapsible (6d94cf315)
- refactor(gateway): fold the provider limits cache into the host (8246f32fc)
- feat(jail): isolate Python execution in native worker (697197a92)
- fix(companion): refine mobile drawing rail (a9396825b)
- fix(gateway): clear Anthropic status after OAuth (7812ab440)
- fix(companion): move drawing tools into side rail (0c6e417e0)
- fix(gateway): fall back after provider quota exhaustion (369888233)
- fix(companion): use icons and frame zoom controls (7b10e6d91)
- fix(companion): move drawing check into pencil slot (b60e4a6f1)
- feat(companion): use JetBrains Mono throughout (e160f1b4b)
- chore(release): record companion build 5347 (6c71f80da)
- fix(companion): let the sessions list scroll under the home indicator (285fe174b)
- feat(companion): Present phone pairing methods as alternatives, not sequential steps (e497f04a2)
- feat(companion): pair through one field on a three-step page (6414bf9b6)
- fix(companion): Pin parked sessions within their project and retain the list header (e9c6a98bb)
- fix(tui): support WSL2 PipeWire recording (accd9987a)
- fix(gateway): enforce snake_case diagnostic codes (50267f18a)
- fix(jail): allow unrestricted shell working directories (8c2318cb5)
- feat(companion): Provide Pake desktop installers and hide Scan QR on desktop (3c0b19da5)
- fix(cli): isolate embedded pytest runtime (f116224f2)
- fix(companion): Remove the row's Fork action; retain forking from a turn (797f3a1a4)
- feat(companion): Support forking from a session row or a specific turn (39f240d8a)
- fix(companion): Reduce the fork menu to two choices (732d13329)
- fix(companion): Limit the fit sheet height to the space below the notch (5879cd361)
- fix(cli): serialize embedded pytest runs (dc7378299)
- fix(companion): move the list toggle off the app bar, read the Mac host natively (4f7e92890)
- feat(companion): add the desktop conversation sidebar (b6b84a7e9)
- fix(companion): align and collapse the desktop sidebar (ebe133f14)
- feat(companion): Split the desktop layout into a session sidebar and transcript (d27a04802)
- fix(companion): Use circular icon buttons for desktop row actions, outside the row columns (f9f48bf25)
- fix(ci): prepare git dependencies on the pinned JDK (3d2a551c3)
- feat(companion): Use the prose font for session titles (69d856be5)
- build(jail): pin the released confinement runtime (7b0831a3d)
- refactor(jail): state the policy in Vis, let the runtime enforce it (00c79662f)
- refactor(sandbox): remove unused Python :fs/access checks (2b4b88d53)
- refactor(providers): fold the limits namespaces into their providers (21b5733d1)
- refactor(providers): fold the provider packs into core and retire extensions/ (ba955012c)
- refactor(languages): fold the Clojure and Python packs into core (91a244578)
- refactor(persistance): fold the SQLite backend into core (3e189d848)
- refactor(cli): remove obsolete search extension (46dc1ce38)
- feat(cli): add GPT-6 Astra Codex model (ad1c989ca)
- test(ci): align retired feature checks (160d88ca7)
- refactor(companion): remove obsolete terminal artifact bridge (5ca55fda5)
- test(core): trim redundant coverage and cap suite heap (2052615d8)
- test(cli): remove redundant schema validation cases (d0d3d2d65)
- test(cli): remove duplicated Python runtime coverage (92023bbcc)
- docs(audit): refresh dependency inventory (0cd7becf5)
- refactor(contract): remove aggregate and trim source commentary (55f185796)
- refactor(contract): validate config only with JSON Schema (6d185c334)
- fix(companion): Expand diagnostics by clicking anywhere in its header (8a3b1c0bc)
- refactor(contract): make JSON Schema the sole contract (927f2ef05)
- chore(release): record companion build 5306 (a569a5fdb)
- fix(companion): stop blurring the composer as the app backgrounds (22cf694c3)
- feat(tui): Provide a standalone app with built-in speech (d6b5d3871)
- fix(engine): keep image descriptions on the foreground provider (db37597a8)
- fix(companion): set diagnostics facts at the dialog detail size (f4f5fa0a1)
- fix(companion): Collapse the diagnostics panel under its header (2b3c3ac8b)
- refactor(companion): Present diagnostics as individual values instead of paragraphs (a3b8752d7)
- feat(companion): add project swipe deletion (582e7c4d6)
- fix(cli): require exact patch anchors (f492ef4de)
- refactor(gh): rebuild the gh extension on typed dataclasses (b3fabd24a)
- chore(deps): bump svar to 0.7.152 (abf347d02)
- feat(companion): Collapse the Application column with its header chevron (dd7eac31d)
- refactor(extensions): adopt uplink in .vis, drop python examples (61837fb82)
- feat(python): object-first tool pattern docs and remote server example (8b374d870)
- fix(gateway): preserve long Copilot turns (bdbce8d53)
- fix(companion): remove divider before project plus (85f0ffd14)
- fix(companion): compact project creation and deletion (0f74acffe)
- fix(companion): target copied session title events (8505aba10)
- refactor(cli): remove Nippy and Ruff sandbox shims (09d04eba6)
- fix(gateway): scope session headers to the start of a provider request (e22a7ec68)
- fix(gateway): reclaim cancelled Python workers (91d453cf6)
- feat(gateway): add session-start provider header hooks (ce942d0d7)
- fix(sandbox): pass the parent's resolved interpreter to its worker (7c4a9990d)
- feat(providers): add Claude Fable 5.1 support (b6d2b99b1)
- fix(companion): move pull-to-search prompt into app bar (08420178f)
- fix(companion): move favorites to row lead (c2c9bff7e)
- fix(runtime): preserve Python extension result objects (faaf0a57d)
- fix(companion): restore queued action gutter (1872145ef)
- fix(companion): preserve partial output after cancellation (e49ac76f3)
- chore(companion): record release entry for build 5275 (f2023ad63)
- chore(companion): record release entries for builds 5209-5232 (b15d79597)
- chore(config): catalog the vis-python-runtime sibling root (933cfebfb)
- feat(sandbox): run a session's extensions in the same interpreter as its sandbox (e9158d8d2)
- fix(shell): resolve the runtime library in the process that spawns (22d51ff00)
- revert(repo): take somebody else's working tree back out of my commit (c37c135de)
- feat(sandbox): give each gateway session its own Python worker process (6bb886915)
- refactor(sandbox): make the python child a worker, one per key (4dce4ceb3)
- fix(gateway): stop every turn a session is running, and keep the session (a951a8d70)
- perf(gateway): build a session when one is asked for, not four at boot (367bb4a13)
- fix(sandbox): warn on a crossed session only when it was not the caller's (8eba77e1d)
- fix(extensions): bind the host only when there is an interpreter to bind (9e0f54b1e)
- perf(cli): remember the prep answer instead of asking on every command (9ce67eead)
- feat(extensions): give a trusted extension the filesystem through vis.fs (df514f6d0)
- fix(sandbox): authorize a host call against the caller the interpreter names (7479ae44b)
- build(lint): lint sandbox leases as their own form rather than let (2fb8d37da)
- feat(sandbox): let the jail switch decide the guest's confinement (128d6d90e)
- fix(sandbox): preserve runtime bindings while initializing the environment (6344faa4a)
- refactor(sandbox): stop repairing the subprocess redirect CPython does itself (416f79df8)
- refactor(sandbox): use CPython descriptor management in the sandbox (4621f1d13)
- fix(sandbox): start the interpreter once and let the second session wait (e486a1de9)
- fix(cli): provide a protected Python println (52231562f)
- fix(companion): keep stop control circular (f030957e1)
- fix(companion): balance project header controls (96a1c122c)
- fix(companion): Make queued and send controls circular (c6cd6d1cc)
- fix(companion): align thinking with user prose (67fe76eef)
- chore(cli): merge main into CPython migration (95c11d80e)
- feat(runtime): adopt native CPython process runtime (6eaff8b07)
- fix(cli): protect Python output callables (4d1f465ff)
- fix(theme): strengthen TokyoNight companion contrast (9a2c1a3d1)
- feat(theme): add all TokyoNight styles (07d5639d8)
- refactor(cli): remove extension helper commands (64b1de671)
- feat(cli): support object tool namespaces (16076dc7f)
- chore(repo): merge current main into CPython migration (af5e0dee1)
- fix(engine): stop retrying exhausted output requests (c6d3317b2)
- docs(providers): explain managed authentication setup (31bb9d090)
- fix(providers): authenticate managed providers on first use (66586f212)
- fix(companion): Add a bottom border to the session list (04dbe734e)
- chore(repo): reformat Clojure sources with zprint (24cb0325f)
- refactor(tui): drop cinema MP4 export and the commit convention test (345d741a3)
- refactor(python): drop the anydoc sandbox door (966e46523)
- test(ci): stop policing the merge commit GitHub builds for a pull request (0381c6b25)
- fix(sandbox): support package installation and import before prior initialization (aca874e9e)
- feat(python): fetch the embedded interpreter from its release archive (55226d959)



## [v0.1.42] - 2026-09-05

### Changed
- Consolidate Python worker execution in vis-python-runtime 0.4.2 and initialize session sandboxes lazily.
- Share host certificate trust with native Python and preserve pip index, certificate and proxy options.
- Build native releases with GraalVM CE 25.3.4.1; allow ordinary JVM launches on stock JDK 25+.
- Package Python guest modules with the native distribution and verify wrapper-based wheel installation.
- refactor(jail): state the confinement policy in Vis and let the runtime enforce it; `jail.mach_services` becomes the platform-neutral `jail.keychain: true`
- feat(zai): make GLM-5.3-Flash the default Coding Plan model through svar 0.7.146
- fix(live): answer a live-view tap without waiting out the provider tick
- feat(gateway): authenticate GitHub CLI through private human input
- fix(companion): reveal live artifacts after an interrupt
- refactor(extensions): expose one GitHub Actions watcher for both runs and pull-request checks
- fix(gateway): supersede explicit GitHub run watches when replacement runs start
- fix(live): rewrite a live log pane without pumping copies into its record
- fix(live): read archived focus snapshots using wire-format keys
- fix(sandbox): start the interpreter once and let the second session wait
- refactor(sandbox): use CPython descriptor management in the sandbox
- refactor(sandbox): stop repairing the subprocess redirect CPython does itself
- fix(sandbox): preserve runtime bindings while initializing the environment
- fix(sandbox): authorize a host call against the caller the interpreter names
- feat(extensions): give a trusted extension the filesystem through vis.fs
- fix(extensions): stop the first Python extension failing where there is no interpreter to bind
- perf(gateway): build a session when one is asked for, not four at boot
- fix(gateway): stop every turn a session is running, and keep the session
- feat(sandbox): give each gateway session its own Python worker process
- feat(sandbox): run a session's extensions in the same interpreter as its sandbox
## [v0.1.41] - 2026-08-21

### Changed
- chore(release): v0.1.41
- feat(companion): tighten composer footer spacing
- feat(tui): clarify response footer controls
- feat(live): return optimized model results
- fix(cli): merge Ubuntu and Windows trust in WSL
- fix(companion): keep keyboard open after send
- fix(companion): retain finished job details
- fix(companion): Disable justification in fenced code
- fix(companion): Disable justification in Markdown code spans
- refactor(extensions): remove duplicate CI activity
- fix(companion): resume Android beta publishing
- chore(cli): bump svar to 0.7.126
- refactor(extensions): share live view test harness
- fix(companion): rename quick reasoning effort to low
- fix(companion): restore the verbosity composer control
- style(companion): preserve live artifact formatting
- fix(companion): settle superseded CI states
- fix(cli): find parent tests for nested sources
- fix(companion): scope tester notes to app changes
- docs(companion): record TestFlight build 4618
- docs(cli): record parinferish 0.1.1 in audit
- fix(companion): sync selected GitHub job
- docs(companion): record TestFlight build 4615
- fix(cli): Use parinferish closing-delimiter relocation
- feat(cli): Use Windows trust stores through WSL
- feat(cli): discover system certificate stores
- fix(tui): Keep finished live runs in stable positions
- chore(cli): add clj-parinferish workspace root
- fix(extensions): isolate live views from test runs
- fix(companion): keep short responses beside composer
- fix(extensions): show GitHub run start time
- fix(companion): load session totals with list
- fix(live): improve GitHub watch recovery and identify NDJSON records
- fix(companion): keep composer pinned during keyboard dismissal
- fix(companion): Collapse repeated live-run snapshots
- fix(tui): stop watching superseded CI runs
- fix(companion): preserve interrupted live records
- fix(tui): show live CI job activity
- ci(release): use GitHub-hosted macOS runners
- docs(gateway): refresh dependency audit
- build(gateway): bump svar to 0.7.125
- feat(tui): minimize active live views
- fix(tui): expand and focus live CI jobs
- chore(release): merge concurrent main update
- fix(release): install macOS native test dependency
- fix(shell): slice log pages as output text
- fix(release): install macOS native test dependency
- fix(shell): slice log pages as output text
- fix(gateway): scale folding budget for small contexts
- feat(shell): page log windows on the handle
- ci(release): run macOS native image on Blacksmith
- feat(companion): focus live CI jobs
- chore(gateway): merge concurrent main update
- fix(gateway): count every successful session fold
- fix(gateway): skip auto-title after cancelled turns
- fix(gateway): preserve the session's selected provider
- fix(engine): unwedge a turn queued behind a leaked Python GIL
- fix(editing): check access to requested grep paths rather than their parent directories
- fix(loop): keep the record of a view a stopped block abandoned
- build(ci): run every macOS job on our own Apple-silicon runner
- fix(ci): close the test sandboxes that were exhausting the heap
- ci(gateway): give the Linux test suite the heap it needs
- fix(ci): resolve the lint and test failures blocking the pipeline
- fix(companion): settle Settings on the machine a session came from
- docs(docs): state the boundary, do not prescribe the call site
- docs(docs): a Path crosses a tool boundary as itself
- fix(docs): let a lower-case ask reach a camelCase name
- fix(companion): persist machine-unreachable state detected by this device
- refactor(cli): drop the duplicate by-cwd view from tool results
- docs(python): a capped grep names next(r), not a retyped call
- refactor(python): walk grep pages with next(), not more()
- fix(tui): copy short thinking blocks independently
- fix(tui): apply settings through gateway
- feat(python): page a capped grep from the result itself
- docs(changelog): record the shell out rename and the daemon live view
- refactor(shell): name the merged pty stream out
- fix(tui): render live views opened by the serve daemon
- fix(python): give the PIL shim Pillow's whole helper-module surface
- fix(loop): stop create-environment abandoning its sandbox when a later step fails
- feat(sandbox): centralize sandbox teardown and its ordering
- fix(python): close the Engine with contexts built outside python-extensions
- docs(cli): document merged pty stderr and stdout
- fix(companion): shorten the composer's queued placeholder
- fix(cli): close the PIL shim's remaining Pillow gaps
- fix(companion): let the human, not the mounted screen, take a share
- fix(sandbox): give PIL the CSS colours, hsl wheels and a real mode filter
- feat(companion): accept shared files and let the share pick its session
- fix(companion): preserve machine scope after one failed read
- fix(python): hold the condition lock across gather children
- feat(config): declare a non-secret literal in environment:
- docs(release): record companion TestFlight build 4546
- feat(shell): scroll the log line window back up with a negative count
- fix(tui): Render recording transcripts as quotations, not code
- fix(companion): Render memo transcripts as quotations instead of decorated blocks
- fix(loop): Dispose of environments replaced by cache inserts
- fix(cli): Normalize near-matching tool keywords instead of rejecting calls
- fix(tui): Wrap recording transcripts at word boundaries
- feat(companion): Open a recording's transcription below its player
- feat(tui): Collapse recording transcripts under their associated turn
- feat(gateway): Include attached recording transcriptions in the model's manifest
- feat(config): Allow issued credentials to specify their API format
- docs(docs): Split long documentation paragraphs into lists, tables and steps
- fix(tui): Include live-view row types in the SDK wheel
- feat(config): Use one validated API-format vocabulary with normalized inputs
- fix(companion): Identify the live view shown in the running row
- fix(tui): Identify the live view shown in the running row
- docs(cli): Standardize tool documentation pages and validate them against handlers
- feat(extensions): Update GitHub watches continuously and retain one final view
- fix(cli): keep project-scoped blocks out of the machine store
- fix(companion): Use the extension to identify Android octet-stream selections
- fix(tui): Isolate dropped recording paths in the same way as image paths
- feat(gateway): Detect all supported recorder formats, not only m4a
- docs(docs): Validate documentation against one page structure
- feat(cli): run_tests takes deps.edn aliases for the clean-JVM run
- feat(companion): reach any file from + and play what it cannot show
- feat(gateway): accept voice recordings as attachments
- docs(cli): document the required parameters enforced by language operations
- chore(deps): bump imaging to 0.1.10 to support empty presentations
- chore(deps): bump svar to 0.7.124
- test(providers): prove MANAGED crosses the Python extension boundary
- docs(cli): run_tests and repl_eval state requiredness and the `project` spelling
- feat(providers): let an extension declare a MANAGED provider
- fix(language-surface): accept project as cwd for all language operations
- fix(tui): show OPTION content in the panel and wrap wide headings
- docs(release): record the TestFlight builds 4488 and 4508
- fix(tui): measure dialog widths in lanterna columns, not chars
- fix(human-input): attach late close records to their iteration after the block ends
- docs(docs): drop sub-agent vocabulary and the drifting host-op count
- fix(tui): show finished runs as transcript rows rather than live-panel content
- fix(python): one spelling, runner, for the test backend on every surface
- perf(companion): Fetch notification state once per machine
- fix(python): Accept pathlib.Path wherever shims accept paths
- fix(companion): Fetch machine notification state before opening its settings row
- test(python): dispose three more single-test sandboxes
- fix(extensions): Watch GitHub runs until completion
- style(repo): format every namespace with the canonical formatter
- fix(build): Handle binding forms inside #() without formatter failures
- fix(gateway): Retire inactive client leases
- refactor(gateway): identify a source build by its commit alone
- fix(human-input): Exclude watched-run time from execution deadlines
- feat(cli): Show the gateway's current build and available replacement
- fix(human-input): Attribute live-view wait time to the watching block
- fix(languages): Report failed REPL starts consistently across languages
- fix(gateway): refuse a status this build cannot read
- feat(gateway): identify a dev build by its commit, not by "dev"
- feat(gateway): Replace an idle daemon when a new build is available
- fix(languages): one REPL lifecycle contract for every language
- fix(gateway): Stop managed daemons when no clients remain
- test(languages): read pack test counts by their contract names
- fix(language-surface): refuse a bare string where repl options belong
- fix(language-surface): Interpret repl_stop's first argument as its ID regardless of later arguments
- docs(config): point whole-store writers at update-machine-config!
- test(posix-shim): dispose the sandboxes this suite builds for itself
- fix(companion): Apply the stored palette on the first frame
- test(network-guard): close the Engine with the sandbox it belongs to
- test(config): cover removed_providers in the exhaustive config fixture
- feat(providers): make deleting a provider actually delete it
- test(python): Restrict each test sandbox to that test's lifetime
- fix(gateway): say why a provider cannot be deleted instead of silently refusing
- docs(language-surface): Document the four REPL lifecycle operations
- docs(cli): describe ls's tree string where the sandbox reads it
- fix(gateway): Count folds from turn context records
- fix(gateway): let /projects/overview and /projects/:pid coexist
- feat(companion): Render project counts from the gateway overview
- feat(cli): render ls as one compact tree string
- fix(companion): Inset panel actions rather than extending them to the panel edges
- chore(python): format _outside.py the way ruff 0.16.3 does
- fix(companion): Match the notification action to the panel action container
- fix(companion): Show newly created sessions without requiring a filter tap
- docs(gateway): correct the remote-target claims to what the code does
- feat(companion): Fork a session or selected turn from its row actions
- fix(gateway): Store settings without merging configuration levels
- fix(python): Verify the first live-view operation after machine startup
- feat(extensions): watch a GitHub Actions run in one live view
- fix(companion): Open the project inventory rather than the browser from the projects icon
- fix(loop): Preserve printed output in failed-block responses
- docs(cli): name the remote gateway flags in help, not only in the docs
- fix(gateway): Avoid boxing the log-page window and remove unused test bindings
- fix(sandbox): repair the PIL envelope arity, and stop repeating the scope
- feat(sandbox): Declare guest exports in shims and manage their lifetime automatically
- fix(sandbox): Restrict guest host objects to the session that opened them
- docs(test): Document duplicate registration in the shared sandbox
- refactor(loop): Remove child-environment code used only by sub_loop
- fix(python): one GraalPy Engine per session, not one per process
- refactor(harness): Remove agent() and all sub_loop callers
- docs(release): record the TestFlight build testers now have
- refactor(human-input): Make sink-only functions private
- fix(human-input): Serve completed view records and persist them on stop
- feat(human-input): Save finished live views as artifacts
- fix(contract): Stabilize the live materializer used by the TUI channel
- refactor(gateway): serve on Jetty 12 core, drop the ee9 servlet layer
- docs(gateway): name the commands a remote target does not redirect
- feat(gateway): Control a remote gateway from the command line
- test(gateway): Test that gateway shutdown publishes pending patches
- refactor(gateway): Remove unused live-view data and flush patches on stop
- feat(human-input): Arrange live views with the same groups as forms
- fix(companion): Show the pull-to-search activation state
- fix(companion): load the session list behind an open transcript
- fix(companion): Keep turns before and after the visible turn laid out
- test(tui): Show the entire aside section and test is_aside outside Vis
- feat(tui): Fill the section, render inline Markdown and support aside nodes
- feat(human-input): Allow users to stop any live view with a note
- feat(companion): watch and stop a live view from the phone
- feat(cli): open live views from a Python extension

### Package changes

#### com.blockether/vis
- chore(release): v0.1.41 (845c396e5)
- feat(companion): tighten composer footer spacing (8e6180024)
- feat(tui): clarify response footer controls (e9a90f4cb)
- feat(live): return optimized model results (ec9864ec8)
- fix(cli): merge Ubuntu and Windows trust in WSL (aeceaa0ce)
- fix(companion): keep keyboard open after send (cc88261f5)
- fix(companion): retain finished job details (4bed954db)
- fix(companion): Disable justification in fenced code (4a67ac707)
- fix(companion): Disable justification in Markdown code spans (eaee188a7)
- refactor(extensions): remove duplicate CI activity (28e9aaa51)
- fix(companion): resume Android beta publishing (c724b13ce)
- chore(cli): bump svar to 0.7.126 (994c7ff07)
- refactor(extensions): share live view test harness (b16203edf)
- fix(companion): rename quick reasoning effort to low (19cc394e2)
- fix(companion): restore the verbosity composer control (6787fe808)
- style(companion): preserve live artifact formatting (0e34d4c7a)
- fix(companion): settle superseded CI states (57d22fccb)
- fix(companion): scope tester notes to app changes (4485e3c8b)
- docs(companion): record TestFlight build 4618 (27a5ffbea)
- docs(cli): record parinferish 0.1.1 in audit (02602989f)
- fix(companion): sync selected GitHub job (73bce25d5)
- docs(companion): record TestFlight build 4615 (7b847c0a4)
- fix(cli): Use parinferish closing-delimiter relocation (e2cd4f701)
- feat(cli): Use Windows trust stores through WSL (485363ecf)
- feat(cli): discover system certificate stores (52677f502)
- fix(tui): Keep finished live runs in stable positions (a614c9029)
- chore(cli): add clj-parinferish workspace root (93d5fdc1d)
- fix(extensions): isolate live views from test runs (3c64395a9)
- fix(companion): keep short responses beside composer (992185d5b)
- fix(extensions): show GitHub run start time (fd24cd394)
- fix(companion): load session totals with list (58c8a3815)
- fix(live): improve GitHub watch recovery and identify NDJSON records (089547073)
- fix(companion): keep composer pinned during keyboard dismissal (8b07ee528)
- fix(companion): Collapse repeated live-run snapshots (f0500d788)
- fix(tui): stop watching superseded CI runs (8094319b3)
- fix(companion): preserve interrupted live records (ef73c0271)
- fix(tui): show live CI job activity (c15bcc121)
- ci(release): use GitHub-hosted macOS runners (4ad2f023c)
- docs(gateway): refresh dependency audit (183f72652)
- build(gateway): bump svar to 0.7.125 (18173bba8)
- feat(tui): minimize active live views (a94cc8278)
- fix(tui): expand and focus live CI jobs (6f5d67865)
- fix(release): install macOS native test dependency (9e0c63d91)
- fix(shell): slice log pages as output text (5ff3caaf6)
- fix(gateway): scale folding budget for small contexts (e33c08ab8)
- feat(shell): page log windows on the handle (448463804)
- ci(release): run macOS native image on Blacksmith (fb934f4f4)
- feat(companion): focus live CI jobs (47cc50ac3)
- fix(gateway): skip auto-title after cancelled turns (851f41948)
- fix(gateway): preserve the session's selected provider (0e5fdf521)
- fix(engine): unwedge a turn queued behind a leaked Python GIL (b3c78e43f)
- fix(editing): check access to requested grep paths rather than their parent directories (b9af259d4)
- fix(loop): keep the record of a view a stopped block abandoned (df1280ba5)
- build(ci): run every macOS job on our own Apple-silicon runner (d19f66361)
- fix(ci): close the test sandboxes that were exhausting the heap (a91da2786)
- ci(gateway): give the Linux test suite the heap it needs (dab6dfb18)
- fix(ci): resolve the lint and test failures blocking the pipeline (a6b091834)
- fix(companion): settle Settings on the machine a session came from (ef54e2323)
- docs(docs): state the boundary, do not prescribe the call site (4e77cf513)
- docs(docs): a Path crosses a tool boundary as itself (73f906ed2)
- fix(docs): let a lower-case ask reach a camelCase name (3ea6c2711)
- fix(companion): persist machine-unreachable state detected by this device (010d8cde3)
- refactor(cli): drop the duplicate by-cwd view from tool results (86a35379d)
- docs(python): a capped grep names next(r), not a retyped call (28cfaeb62)
- refactor(python): walk grep pages with next(), not more() (aadf51db3)
- fix(tui): apply settings through gateway (0d4114f6e)
- feat(python): page a capped grep from the result itself (133fd9c0f)
- docs(changelog): record the shell out rename and the daemon live view (5c352fefc)
- refactor(shell): name the merged pty stream out (879c79cb9)
- fix(tui): render live views opened by the serve daemon (c0ceb78bb)
- fix(python): give the PIL shim Pillow's whole helper-module surface (e87af58fd)
- fix(loop): stop create-environment abandoning its sandbox when a later step fails (0a80cc775)
- feat(sandbox): centralize sandbox teardown and its ordering (ef71d025e)
- fix(python): close the Engine with contexts built outside python-extensions (251f5d710)
- docs(cli): document merged pty stderr and stdout (094256421)
- fix(companion): shorten the composer's queued placeholder (ab87a9ea3)
- fix(cli): close the PIL shim's remaining Pillow gaps (4dd507f6e)
- fix(companion): let the human, not the mounted screen, take a share (3f97a49f3)
- fix(sandbox): give PIL the CSS colours, hsl wheels and a real mode filter (76fbe2316)
- feat(companion): accept shared files and let the share pick its session (86d3fac0f)
- fix(companion): preserve machine scope after one failed read (e7d184d0c)
- fix(python): hold the condition lock across gather children (e68c119c6)
- feat(config): declare a non-secret literal in environment: (a50b09c86)
- docs(release): record companion TestFlight build 4546 (bd908456b)
- feat(shell): scroll the log line window back up with a negative count (a46b91043)
- fix(companion): Render memo transcripts as quotations instead of decorated blocks (1c2dc41e4)
- fix(loop): Dispose of environments replaced by cache inserts (22210bd3c)
- fix(cli): Normalize near-matching tool keywords instead of rejecting calls (2351576e5)
- feat(companion): Open a recording's transcription below its player (1fc0f9fd0)
- feat(gateway): Include attached recording transcriptions in the model's manifest (898ca2ebd)
- feat(config): Allow issued credentials to specify their API format (fcf08a7d9)
- docs(docs): Split long documentation paragraphs into lists, tables and steps (09fe3914f)
- fix(tui): Include live-view row types in the SDK wheel (8ae7c4067)
- feat(config): Use one validated API-format vocabulary with normalized inputs (845d807d8)
- fix(companion): Identify the live view shown in the running row (3830f09a8)
- docs(cli): Standardize tool documentation pages and validate them against handlers (9ebe5f56f)
- feat(extensions): Update GitHub watches continuously and retain one final view (ede8099e3)
- fix(cli): keep project-scoped blocks out of the machine store (4fa5eccef)
- fix(companion): Use the extension to identify Android octet-stream selections (8a972d1b4)
- feat(gateway): Detect all supported recorder formats, not only m4a (f59a1176f)
- docs(docs): Validate documentation against one page structure (fca795da9)
- feat(cli): run_tests takes deps.edn aliases for the clean-JVM run (a92be52fd)
- feat(companion): reach any file from + and play what it cannot show (c4c0914ec)
- feat(gateway): accept voice recordings as attachments (1fc0d2852)
- docs(cli): document the required parameters enforced by language operations (1534fd728)
- chore(deps): bump imaging to 0.1.10 to support empty presentations (2e9aa9c10)
- chore(deps): bump svar to 0.7.124 (6ed5893c5)
- test(providers): prove MANAGED crosses the Python extension boundary (c79a5679e)
- docs(cli): run_tests and repl_eval state requiredness and the `project` spelling (a91d72e90)
- feat(providers): let an extension declare a MANAGED provider (95a29c152)
- fix(language-surface): accept project as cwd for all language operations (8f35760e0)
- docs(release): record the TestFlight builds 4488 and 4508 (20065edda)
- fix(human-input): attach late close records to their iteration after the block ends (682665bff)
- docs(docs): drop sub-agent vocabulary and the drifting host-op count (2d71f8304)
- fix(tui): show finished runs as transcript rows rather than live-panel content (e379b3b6a)
- fix(python): one spelling, runner, for the test backend on every surface (4719ef96d)
- perf(companion): Fetch notification state once per machine (057697b52)
- fix(python): Accept pathlib.Path wherever shims accept paths (020727bff)
- fix(companion): Fetch machine notification state before opening its settings row (281c28d6a)
- test(python): dispose three more single-test sandboxes (95037c627)
- fix(extensions): Watch GitHub runs until completion (192162006)
- style(repo): format every namespace with the canonical formatter (211f49894)
- fix(build): Handle binding forms inside #() without formatter failures (2575e9a6a)
- fix(gateway): Retire inactive client leases (8670f3a3a)
- refactor(gateway): identify a source build by its commit alone (62ff92d46)
- fix(human-input): Exclude watched-run time from execution deadlines (2a24b9ee9)
- feat(cli): Show the gateway's current build and available replacement (659a7e464)
- fix(human-input): Attribute live-view wait time to the watching block (131618013)
- fix(languages): Report failed REPL starts consistently across languages (2b2ed346c)
- fix(gateway): refuse a status this build cannot read (9687d8ff3)
- feat(gateway): identify a dev build by its commit, not by "dev" (c93567d31)
- feat(gateway): Replace an idle daemon when a new build is available (bcc0c8208)
- fix(languages): one REPL lifecycle contract for every language (8d3849c43)
- fix(gateway): Stop managed daemons when no clients remain (7b1c56db8)
- fix(language-surface): refuse a bare string where repl options belong (15104751e)
- fix(language-surface): Interpret repl_stop's first argument as its ID regardless of later arguments (3bf013412)
- docs(config): point whole-store writers at update-machine-config! (5d3859cdb)
- test(posix-shim): dispose the sandboxes this suite builds for itself (526305a13)
- fix(companion): Apply the stored palette on the first frame (9da688df8)
- test(network-guard): close the Engine with the sandbox it belongs to (7d8173d24)
- test(config): cover removed_providers in the exhaustive config fixture (89ac152c2)
- feat(providers): make deleting a provider actually delete it (e058c8981)
- test(python): Restrict each test sandbox to that test's lifetime (b79dee16b)
- fix(gateway): say why a provider cannot be deleted instead of silently refusing (b839b72c9)
- docs(language-surface): Document the four REPL lifecycle operations (413640b3c)
- docs(cli): describe ls's tree string where the sandbox reads it (831eeb49e)
- fix(gateway): let /projects/overview and /projects/:pid coexist (525f69c7b)
- feat(companion): Render project counts from the gateway overview (21375640d)
- feat(cli): render ls as one compact tree string (e192628bd)
- fix(companion): Inset panel actions rather than extending them to the panel edges (6f15c5ec3)
- chore(python): format _outside.py the way ruff 0.16.3 does (d8b5815db)
- fix(companion): Match the notification action to the panel action container (12ba1ba0a)
- fix(companion): Show newly created sessions without requiring a filter tap (a6746f2b5)
- docs(gateway): correct the remote-target claims to what the code does (f5c63b4a9)
- feat(companion): Fork a session or selected turn from its row actions (f6c426551)
- fix(gateway): Store settings without merging configuration levels (8aba1aa52)
- fix(python): Verify the first live-view operation after machine startup (a075a41c8)
- feat(extensions): watch a GitHub Actions run in one live view (c682f1321)
- fix(companion): Open the project inventory rather than the browser from the projects icon (c2e5d4122)
- fix(loop): Preserve printed output in failed-block responses (f1e879210)
- docs(cli): name the remote gateway flags in help, not only in the docs (f10f05930)
- fix(gateway): Avoid boxing the log-page window and remove unused test bindings (4821af913)
- fix(sandbox): repair the PIL envelope arity, and stop repeating the scope (10aeef006)
- feat(sandbox): Declare guest exports in shims and manage their lifetime automatically (fb58b8fe7)
- fix(sandbox): Restrict guest host objects to the session that opened them (1a7ba8f4c)
- docs(test): Document duplicate registration in the shared sandbox (b4dee14d6)
- refactor(loop): Remove child-environment code used only by sub_loop (bb918bd7e)
- fix(python): one GraalPy Engine per session, not one per process (66bff4fd3)
- refactor(harness): Remove agent() and all sub_loop callers (2bafa1de5)
- docs(release): record the TestFlight build testers now have (4f59e0df3)
- refactor(human-input): Make sink-only functions private (f03e0ddb8)
- fix(human-input): Serve completed view records and persist them on stop (3fc614cb1)
- feat(human-input): Save finished live views as artifacts (b943593a5)
- fix(contract): Stabilize the live materializer used by the TUI channel (cb1cd2208)
- refactor(gateway): serve on Jetty 12 core, drop the ee9 servlet layer (d122fd9df)
- docs(gateway): name the commands a remote target does not redirect (556fc2202)
- feat(gateway): Control a remote gateway from the command line (8574bea26)
- test(gateway): Test that gateway shutdown publishes pending patches (fa732df29)
- refactor(gateway): Remove unused live-view data and flush patches on stop (e4010ffa5)
- feat(human-input): Arrange live views with the same groups as forms (4269ec1a5)
- fix(companion): Show the pull-to-search activation state (1d9620dbf)
- fix(companion): load the session list behind an open transcript (687b121e9)
- fix(companion): Keep turns before and after the visible turn laid out (5b21f1ce9)
- test(tui): Show the entire aside section and test is_aside outside Vis (f36b60e4a)
- feat(tui): Fill the section, render inline Markdown and support aside nodes (2dc4e63c0)
- feat(human-input): Allow users to stop any live view with a note (898b43f77)
- feat(companion): watch and stop a live view from the phone (10ca1f34d)
- feat(cli): open live views from a Python extension (d59111718)

#### com.blockether/vis-channel-tui
- feat(tui): clarify response footer controls (e9a90f4cb)
- fix(tui): Keep finished live runs in stable positions (a614c9029)
- feat(tui): minimize active live views (a94cc8278)
- fix(tui): expand and focus live CI jobs (6f5d67865)
- fix(tui): copy short thinking blocks independently (27bf4deae)
- fix(tui): apply settings through gateway (0d4114f6e)
- refactor(shell): name the merged pty stream out (879c79cb9)
- fix(tui): render live views opened by the serve daemon (c0ceb78bb)
- feat(config): declare a non-secret literal in environment: (a50b09c86)
- fix(tui): Render recording transcripts as quotations, not code (ac9e2bde2)
- fix(tui): Wrap recording transcripts at word boundaries (2132830f7)
- feat(tui): Collapse recording transcripts under their associated turn (e8b8c9e73)
- fix(tui): Include live-view row types in the SDK wheel (8ae7c4067)
- fix(tui): Identify the live view shown in the running row (f03c36211)
- fix(tui): Isolate dropped recording paths in the same way as image paths (6587b6a7a)
- feat(providers): let an extension declare a MANAGED provider (95a29c152)
- fix(tui): show OPTION content in the panel and wrap wide headings (c57466fb0)
- fix(tui): measure dialog widths in lanterna columns, not chars (dfa919688)
- fix(tui): show finished runs as transcript rows rather than live-panel content (e379b3b6a)
- style(repo): format every namespace with the canonical formatter (211f49894)
- fix(companion): Show newly created sessions without requiring a filter tap (a6746f2b5)
- fix(gateway): Store settings without merging configuration levels (8aba1aa52)
- docs(cli): name the remote gateway flags in help, not only in the docs (f10f05930)
- feat(human-input): Save finished live views as artifacts (b943593a5)
- refactor(gateway): Remove unused live-view data and flush patches on stop (e4010ffa5)
- feat(human-input): Arrange live views with the same groups as forms (4269ec1a5)
- test(tui): Show the entire aside section and test is_aside outside Vis (f36b60e4a)
- feat(tui): Fill the section, render inline Markdown and support aside nodes (2dc4e63c0)
- feat(human-input): Allow users to stop any live view with a note (898b43f77)
- feat(companion): watch and stop a live view from the phone (10ca1f34d)
- feat(cli): open live views from a Python extension (d59111718)

#### com.blockether/vis-foundation-bridge
- docs(cli): Standardize tool documentation pages and validate them against handlers (9ebe5f56f)
- style(repo): format every namespace with the canonical formatter (211f49894)
- feat(cli): open live views from a Python extension (d59111718)

#### com.blockether/vis-foundation-search
- style(repo): format every namespace with the canonical formatter (211f49894)
- feat(cli): open live views from a Python extension (d59111718)

#### com.blockether/vis-foundation-voice
- feat(gateway): Include attached recording transcriptions in the model's manifest (898ca2ebd)
- style(repo): format every namespace with the canonical formatter (211f49894)
- feat(cli): open live views from a Python extension (d59111718)

#### com.blockether/vis-language-clojure
- fix(cli): find parent tests for nested sources (a2d6ae373)
- fix(cli): Use parinferish closing-delimiter relocation (e2cd4f701)
- refactor(cli): drop the duplicate by-cwd view from tool results (86a35379d)
- feat(cli): run_tests takes deps.edn aliases for the clean-JVM run (a92be52fd)
- style(repo): format every namespace with the canonical formatter (211f49894)
- fix(languages): one REPL lifecycle contract for every language (8d3849c43)
- fix(language-surface): refuse a bare string where repl options belong (15104751e)
- fix(language-surface): Interpret repl_stop's first argument as its ID regardless of later arguments (3bf013412)
- docs(language-surface): Document the four REPL lifecycle operations (413640b3c)
- fix(companion): Show newly created sessions without requiring a filter tap (a6746f2b5)
- feat(cli): open live views from a Python extension (d59111718)

#### com.blockether/vis-language-python
- fix(extensions): isolate live views from test runs (3c64395a9)
- refactor(cli): drop the duplicate by-cwd view from tool results (86a35379d)
- fix(python): one spelling, runner, for the test backend on every surface (4719ef96d)
- style(repo): format every namespace with the canonical formatter (211f49894)
- fix(languages): Report failed REPL starts consistently across languages (2b2ed346c)
- fix(languages): one REPL lifecycle contract for every language (8d3849c43)
- test(languages): read pack test counts by their contract names (aae6e5046)
- fix(language-surface): refuse a bare string where repl options belong (15104751e)
- fix(language-surface): Interpret repl_stop's first argument as its ID regardless of later arguments (3bf013412)
- docs(language-surface): Document the four REPL lifecycle operations (413640b3c)
- fix(companion): Show newly created sessions without requiring a filter tap (a6746f2b5)
- feat(cli): open live views from a Python extension (d59111718)

#### com.blockether/vis-language-typescript-bun
- style(repo): format every namespace with the canonical formatter (211f49894)
- fix(languages): Report failed REPL starts consistently across languages (2b2ed346c)
- fix(languages): one REPL lifecycle contract for every language (8d3849c43)
- test(languages): read pack test counts by their contract names (aae6e5046)
- fix(language-surface): refuse a bare string where repl options belong (15104751e)
- fix(language-surface): Interpret repl_stop's first argument as its ID regardless of later arguments (3bf013412)
- docs(language-surface): Document the four REPL lifecycle operations (413640b3c)
- fix(companion): Show newly created sessions without requiring a filter tap (a6746f2b5)
- feat(cli): open live views from a Python extension (d59111718)

#### com.blockether/vis-persistance-sqlite
- fix(live): improve GitHub watch recovery and identify NDJSON records (089547073)
- fix(gateway): count every successful session fold (71e3b7335)
- feat(gateway): Include attached recording transcriptions in the model's manifest (898ca2ebd)
- fix(human-input): attach late close records to their iteration after the block ends (682665bff)
- style(repo): format every namespace with the canonical formatter (211f49894)
- fix(gateway): Count folds from turn context records (2afd2a92c)
- refactor(harness): Remove agent() and all sub_loop callers (2bafa1de5)
- feat(cli): open live views from a Python extension (d59111718)

#### com.blockether/vis-provider-alibaba
- style(repo): format every namespace with the canonical formatter (211f49894)
- feat(cli): open live views from a Python extension (d59111718)

#### com.blockether/vis-provider-anthropic
- style(repo): format every namespace with the canonical formatter (211f49894)
- feat(cli): open live views from a Python extension (d59111718)

#### com.blockether/vis-provider-github-copilot
- style(repo): format every namespace with the canonical formatter (211f49894)
- feat(cli): open live views from a Python extension (d59111718)

#### com.blockether/vis-provider-openai-codex
- style(repo): format every namespace with the canonical formatter (211f49894)
- feat(cli): open live views from a Python extension (d59111718)

#### com.blockether/vis-provider-opencode-go
- style(repo): format every namespace with the canonical formatter (211f49894)
- feat(cli): open live views from a Python extension (d59111718)

#### com.blockether/vis-provider-openrouter
- style(repo): format every namespace with the canonical formatter (211f49894)
- feat(cli): open live views from a Python extension (d59111718)

#### com.blockether/vis-provider-standard
- style(repo): format every namespace with the canonical formatter (211f49894)
- feat(cli): open live views from a Python extension (d59111718)

#### com.blockether/vis-provider-zai
- style(repo): format every namespace with the canonical formatter (211f49894)
- feat(cli): open live views from a Python extension (d59111718)



### Changed

- feat(live,extensions): `LiveView.close(model_result=…)` can return a model-specific string while preserving the complete final picture and focus snapshots exclusively for the human artifact. GitHub watches now return one compact JSON diagnostic with run metadata, every job’s id/outcome/timing and nested step list, plus one bounded log tail for each failed job; field schemas occur once and the artifact tree is never duplicated into that result.

- fix(live,companion,extensions): finished live artifacts now retain a bounded picture for every row of a focusable table. Reopened GitHub runs can switch jobs locally to inspect each job's final steps and log after the watcher process has exited; these archive-only pictures stay out of the model verdict and live close broadcast.

- refactor(extensions): the GitHub live view no longer renders a run-wide Activity feed that duplicated job states and selected-job steps. The job table remains the run overview, while selecting a row gives that job's steps and log; provider retries remain visible in the run status.

- refactor(extensions): use the shared `vis.testing.LiveRecorder` harness for isolated open/patch/state/focus/close materialization and exact view comparisons. GitHub tests now retain only GitHub polling, fixtures and projections.

- fix(live,companion,extensions): close GitHub watches replaced by newer commits with `superseded`, not `finished`. Queued and running jobs receive the same verdict; running-step indicators, focused-log updates and queued counters stop.

- fix(companion,extensions): highlight every cell in the selected GitHub job row and refresh its steps and log from shared state before the next provider request. Distinguish run-wide activity from selected-job details.

- fix(tui): place finished live runs beside the Python form that opened them. The transcript chevron opens or collapses the read-only record in the live panel.

- fix(extensions): isolate Python extension tests from live user sessions. GitHub watch tests use an in-memory host; the test boundary rejects calls that would publish live views or attach NDJSON records to the conversation.

- fix(extensions): show the GitHub run's start date and time in UTC alongside workflow, branch and focus.

- fix(live,extensions): name live-view records `*.live.ndjson` with media type `application/vnd.vis.live+ndjson`, matching their append-only open/patch/close stream. GitHub watches retain the last valid view during transient polling failures and fail after three consecutive errors. Unknown unfinished states remain running, unavailable job logs are retried, and pull requests without checks finish neutral.
- fix(companion): repeated saved cuts of one settled live run now render as one `RUN` row in the transcript, using the newest cut, instead of one identical row per version.
- fix(extensions): an implicit GitHub watch now stops when a newer commit starts the same workflow on the same branch and event. The live card marks the old run as superseded, links to its replacement, and returns that reason to the model instead of polling obsolete work indefinitely; a caller that explicitly names a historical run still watches exactly that run.
- fix(live,companion): publish live-view close events after attaching the record to its iteration, allowing Companion to refresh the transcript immediately. Records attached after block completion also reach the next model request as filename, attachment ID and `read_attachment(…)` reference.
- fix(shell): support text slicing on shell log results: `status_res.logs()[-4000:]` slices `out` instead of raising KeyError. String-key lookup, JSON, mutation and iteration retain dictionary behavior; other shell result maps remain nonsliceable.
- feat(shell): add shell-log pagination with `next(page)`, `next(page, None)` and `page.pages(max_pages=…)`. Pages preserve the original id, lines and limit; `pages` includes the current page and defaults to ten pages. Negative windows stop at byte zero; forward windows stop at the snapshot's EOF. Later output requires a fresh `sh.logs()`. Results remain dictionaries whose ordinary iteration yields keys.
- feat(live): make GitHub watches interactive live views. Activity shows job and step changes plus newly failed job logs. Focusable job tables use shared `is_focusable` / `focused_ids` state across Python, engine, gateway and Companion. Running jobs are focused by default; user selections update steps and logs, persist across row updates and override stale polling defaults. Companion uses full-width 44px row controls with `aria-pressed`; non-focusable tables remain unchanged.
- fix(live): show focused jobs' current step or runner wait while GitHub job logs remain unavailable. Job and step durations update on every poll, with an explicit log-publication note. When a job finishes, its raw log replaces the progress summary; transition history and failed-job log tails remain unchanged.
- fix(engine): recover from Python contexts whose GIL remains locked after cancellation. After acquiring the turn lock, a bounded detached probe evaluates `None`; an unresponsive context is detached and replaced once per acquisition without blocking on disposal. Busy contexts are still awaited. Recovery may reset sandbox variables but preserves the conversation.
- test(loop): make the sandbox-roots test list its own fixture directory instead of the whole home directory. This prevents native directory reads from exceeding the evaluation timeout and blocking context cleanup; the test file completes in 34 seconds.
- fix(loop): preserve live-view records and already-printed output when a block is cancelled or times out. Engine-thread cleanup uses its own artifact collector, adds the record to the block outcome and includes its verdict in model-visible output.
- refactor(language-surface): remove duplicate directory-grouped `by-cwd` results from `format_code`, `lint_code` and `run_tests`. Retain the flat `findings`, `files` and `failures` lists with full paths; update the contract and both language packs.
- feat(python): add pagination to grep text results: `next(g)`, `next(g, None)`, bounded lazy `pages()` and `all()`. The page preserves the entire original options map and exposes `next_offset`; bounded aggregation reports remaining output. String operations, slicing, printing, `.get('op')` and character iteration remain unchanged.
- refactor(shell): rename merged pty output to `out` / `out_omitted_chars` across run, handles, logs, wait, type and stop. Both stdout and stderr appear in order in this stream. Update shell cards, documentation and the standalone SDK; remove the stdout alias (issue #137).
- fix(tui): render daemon-originated live views in the TUI by projecting gateway open/patch/close events. Preserve engine IDs and sequence numbers, log invalid frames, replay open views on mid-run attachment and ignore duplicate or outdated patches and closes.
- feat(config): support explicit non-secret configuration values such as `VIS_MANAGED: {literal: "true"}` through the shared environment resolver. Managed REPLs, tests, shells and extensions use the same value. Bare scalar declarations and literals under credential-like names remain invalid. Per-call env deltas also accept the literal wrapper.
- fix(python,cli): normalize common attachment, grep and shell keyword variants to canonical names while rejecting duplicate or unknown keys. Preserve normalized grep filters during content search and include the accepted vocabulary in errors. Aliases cover attachment filename/label/source, grep paths/include/context/limit and shell lines/seconds.
- feat(shell): support forward and backward line windows in `sh.logs`: positive counts read after an offset, negative counts read before it. Backward windows never exceed their starting offset; truncated windows report `is_eof` false.
- docs(python): generate attachment shim documentation from `inspect.signature`. Pages use `__vis_calls__` / `__vis_keys__`, consistent required markers, per-key notes and Raw result descriptions; tests compare documented keys with live signatures in both directions.
- fix(python): complete Pillow 10 helper-module APIs, including ExifTags, TiffTags.lookup, palette operations, ImageMath, parser context management, feature tables, ImageShow and GUI adapters. Apply UnsharpMask thresholds, preserve font arguments and variants, expose filter kernels and Color3DLUT.transform, and support image value equality, identity hashing, deepcopy, NumPy array access and format MIME types. Document remaining shim limitations in `doc("pil")`.
- fix(tui): give active TUI live views a stable four-fifths-height viewport. Use raw signed wheel deltas without transcript momentum. Focusable rows are full-width targets marked ○ / ●; selection uses the shared engine or gateway action and ordinary patches. Read-only completed records have no controls.
- fix(tui): allow running TUI live views to collapse to a status row without stopping updates. The title control or status row restores the viewport; Escape restores it before showing the interruption-note field.
- docs(cli): standardize tool documentation and validate language parameters against handlers. Document Python formatting/lint options, Clojure REPL connection options and language-specific test filters. Requiredness uses `:required?`; parameter notes have a six-word limit. Tests enforce note length, requiredness and key order across registered tools.
- fix(tui,companion): show `Vis is showing <view> — live (iter N)` while a live view is open in TUI or Companion. Restore the ordinary turn phase after closure; completed runs appear in the transcript.
- fix(extensions): update GitHub watches with changed jobs, focused steps and failed-job log tails as soon as each job completes. Poll every 3 seconds while jobs run and 8 seconds while queued. Return the final counters, failed job and log tail within the engine's 120-line budget rather than the full update history.
- fix(python): support saving and reopening empty presentations by detecting `ppt/presentation.xml` rather than requiring slide files. Pin imaging 0.1.10, which fixes the incorrect workbook-format error.
- fix(language-surface): accept `project` as `cwd` across language tools and reject conflicting directory values. Document actual requiredness and workspace-root defaults. `repl_connect` is Clojure-only and supports shadow-cljs builds; `run_tests` supports build selection; `repl_start` launches project REPLs and uses `id` as a Python/Bun label rather than a Clojure ID.
- feat(clj-test): append requested deps.edn aliases to clean-JVM test runs, retaining :test and inherited JVM options. Accept aliases with or without a leading colon; reject them for lein/bb projects. Report when aliases cannot apply to reused nREPL or shadow-cljs runs. Document repl_start aliases as additions to :dev and :test.
- fix(human-input): attach live-view records to their opening iteration when the block collector has already closed. Resolve the owning turn directly so an iteration's first artifact can be a live record.
show completed runs as persistent transcript rows with title, verdict, line count and duration. TUI opens read-only records in the live panel; Companion opens them full-screen and fetches bytes on demand. Multiple completed runs remain accessible and expose no stop or input controls.
- fix(python): normalize `os.PathLike` inputs in image-save and plotting shims before selecting file-object or filename behavior. PIL detects file objects by `.write`; plotting chooses the same format for string and Path filenames.
- fix(extensions): remove the arbitrary 90-minute limit and minutes parameter from GitHub watches. Watches end on provider completion, an unrecoverable error or user interruption; the extension documentation defines the same lifecycle rule.
- fix(human-input): suspend a block's evaluation deadline while it has an open live view. Restore the base budget from the time the view closes. Timeout or cancellation closes abandoned views with their current contents, while views deliberately retained between blocks remain open.
- fix(companion): give live-status headlines full width and place detail text below them to avoid word-per-line wrapping on phones.
- fix(languages): standardize REPL startup failures as message, exit and log_tail across languages. Drain child stderr from startup to avoid pipe blocking and lost diagnostics. Report running, pid and cmd only for live interpreters; failed Bun starts no longer register live resources.
- fix(languages): standardize REPL lifecycle behavior: reuse live REPLs, reject changed environments by key, report environment names and digests, and use stopped/not-managed with status down. Centralize comparison and errors in process-jail; wait for the Bun handshake before reporting started.
- refactor(language-surface): replace repl's op string with repl_start, repl_status, repl_stop and repl_connect. Keep bare-ID and language-led stop forms; remove restart in favor of explicit stop and start.
- fix(language-surface): reject bare strings where REPL option maps are required. Honor IDs in status and stop calls, report resources alongside per-directory state and update messages that referenced removed repl APIs or session resource keys.
- feat(shell): support per-call shell and REPL environment deltas over workspace dotenv and configured declarations. Null unsets a variable; source maps supply secrets without recording values in call arguments. Validate names and sources and reject unsafe process-initialization variables. REPL identity includes environment names and digests; changed environments require an explicit restart.
- feat(python): return compact tree text from ls instead of structured rows. Include path and directory/file counts, two-character branches, expanded child counts, compact file sizes and blank-line-separated sections for multiple paths. Listings are rendered directly rather than indexed.
- fix(python): flush a live view's first operation immediately after machine startup. Represent never-flushed state as None rather than 0.0 so monotonic-clock origin does not suppress the first update.
- feat(extensions): add GitHub Actions live views with headline, job progress, counters, job table, focused steps, log tail and links. Poll every 5 seconds, slowing to 15 seconds after five minutes; read logs through redirected CLI output and state when GitHub has not published them. Shared pull-request mapping and Python/Clojure envelope tests verify engine acceptance. Replace the extension documentation sketch with this example.
save closed live views as `application/vnd.vis.live+ndjson` attachments addressed by `vis-live://<session-id>/<view-id>`, using read-only storage and inline bytes only below 256 KiB. Preserve interrupted views through the opening block's collector. TUI reopens completed views read-only; Companion displays RUN artifacts, reads only the ends of records above 1 MB and pages logs from the gateway.
- refactor(gateway): replace the servlet-based gateway adapter with Jetty 12 core via info.sunng/ring-jetty9-adapter. Streaming Ring responses use a direct Handler; dependencies decrease from 22 to 10 jars by 1.66 MB. Remove obsolete Jetty CVE pins and ee9 HttpOutput initialization settings. Disable Jetty's separate shutdown hook so stop! remains responsible for cancelling and draining turns before socket closure.
- feat(gateway): support remote gateway targets through --gateway / --gateway-token or VIS_GATEWAY_URL / VIS_GATEWAY_TOKEN. Remote calls do not discover, spawn or manage a local daemon and do not claim a local PID. Support tokenless SSH-tunnel targets; invalid or unreachable targets fail without local fallback. Each TUI process uses one gateway; status and pair use that target, stop refuses remote targets, and --db does not apply.
- fix(gateway): read string-keyed gateway status correctly instead of reporting a running daemon as stopped.
- feat(clj-repl): attach Clojure REPLs to shadow-cljs builds alongside managed JVM REPLs for the same directory. Validate build existence, watch state, nREPL type and connected JavaScript runtime; preserve the selected build for later evaluations.
- feat(clj-test): run selected ClojureScript tests through the project's shadow-cljs build, using :ns-regexp and optional build selection. Determine results from printed counts because shadow-cljs can exit zero after test failures.
- fix(clj-test): answer a `run_tests` path that is NOT on disk with `no such path` plus the deepest part of it that exists, instead of "no tests under it"
- fix(clj-test): select `*_test.cljc` files — a `.cljc` test namespace was invisible to `run_tests`
- feat(clj-test): `run_tests` runs the clojure namespace a call names — `ns` / `nses` / `namespace` / `namespaces` and `var` / `vars` / `only` select instead of being refused
- fix(extensions): make `vis.state` a whole mapping — `pop`, `setdefault`, `update`, `clear`, keys and iteration
- refactor(editing): remove structural editing — `struct_index`, `struct_nodes` and `struct_patch` are gone; `grep` → `cat` → `patch` is the whole editing surface
- feat(python): cover asyncio queues, locks, futures and timeouts in the sandbox shim
- fix(python): resolve tools passed to asyncio.to_thread or run_in_executor within their gather slots
- build(ci): pause scheduled beta native builds after failures on all native platforms; retain manual dispatch
- fix(build): identify dev builds as a separate track and reject dev as an update target
- feat(companion): open search across machines by pulling down the session list
- fix(companion): move the pull-to-search indicator with the touch gesture
- feat(companion): keep an unsaved comment and let it be edited
- build(ci): build the macOS asset on our own runner, and watch the queue
- build(ci): release JVM-only builds until native platform checks pass
- feat(voice): download pocket-tts with every other model
- fix(copilot): authenticate only the account tier associated with the credential
- fix(tui): remove a provider for good, credential included
- refactor(tui): drop provider Log Out for Remove, and ask inside the transient
- refactor(tui): show provider and MCP questions in the panel that initiated them
- fix(providers): Preserve the default-root marker across machine updates

## [v0.1.40] - 2026-08-16

### Changed
- chore(release): v0.1.40
- fix(build): copy every root classpath path into the native image
- release: update release notes for v0.1.39

### Package changes

#### com.blockether/vis
- chore(release): v0.1.40 (382410b19)
- fix(build): copy every root classpath path into the native image (c1b39d0a1)
- release: update release notes for v0.1.39 (ed3eeb944)

## [v0.1.39] - 2026-08-16

### Changed
- fix(shell): keep the output a pty child printed just before it exited
- fix(shell): stop a pty child inheriting the parent's descriptors
- fix(ci): track the clj-kondo configs imported from dependencies
- chore(release): v0.1.39
- fix(companion): read the artifact overlay after its bytes arrive
- build(ci): build the macOS asset on a hosted runner, never a self-hosted one
- feat(build): let native-image size its own builder heap, and measure it
- fix(companion): put the image viewer's Save button in its header beside Close
- fix(companion): shorten settings headers and close the final group border
- fix(ci): make the hosted macOS fallback fit the free runner
- fix(companion): raise the annotator composer above the keyboard
- feat(build): build the beta track on free hosted runners rather than the macOS builder
- fix(companion): reconnect unreachable machines in the background outside the All view
- feat(build): stamp every native runtime with the commit that built it
- fix(cli): resolve PIL colors by image mode and replace drawn pixels
- fix(sandbox): answer two bands for an 'LA' image, as Pillow does
- docs(companion): record TestFlight build 4319 in the app changelog
- fix(companion): brand the launch screen and name the Android channel
- fix(companion): reopen a session where the reader stopped reading
- fix(sandbox): read a paste mask's alpha band, not its blue channel
- fix(companion): Generate Android launcher and notification icons from the iOS source
- fix(companion): Fetch one session-list page when the list is unchanged
- fix(companion): tag Android alerts so the badge can clear
- fix(sandbox): Allow attachment references in the block that created them
- feat(companion): Set the app badge to the pending notification count
- fix(companion): Put an opened note's Save button in its header
- fix(companion): Indicate operation state with a status dot
- fix(companion): Describe the consequences in destructive-action confirmation
- feat(tui): Replace the speech toggle with voice conversation controls
- fix(companion): keep a project folded once you have folded it
- fix(companion): Remove voice-section borders and the Off route
- docs(docs): plan making every capability an extension of one contract
- refactor(contract): make the Python host an object, not a dict
- fix(companion): Remove the MCP header and move its action to the last list row
- feat(contract): give the host contract its own package
- fix(companion): Color the Providers action amber and unpin the blocked banner
- fix(companion): make single settings actions full-width and align status indicators
- fix(companion): preserve session-list position as machine data arrives
- fix(companion): resume live-session following when the reader reaches the end
- fix(companion): use one notification action and reduce nested-header emphasis
- feat(extensions): gate the Clojure host surface with a contract
- fix(companion): restore the Machines action and reduce emphasis on Providers
- fix(companion): limit the Providers header to its title and a short action label
- refactor(loop): drop the native-tool leftovers from the one-tool wire
- fix(companion): add machine-panel borders and shorten header descriptions
- feat(run-tests): give a test run ten minutes in every pack
- feat(sandbox): give a Python block five minutes before the backstop
- docs(python): write the package README example in the formatter's own shape
- feat(gateway): show sessions awaiting user input in the machine list
- ci(python): verify the Python package on the engine's minimum supported Python version
- fix(python): dispatch the outside shell from the contract's own vocabulary
- feat(gateway): fold every window a fold_session key names
- perf(companion): fill pulled-in history sixteen segments a frame, not two
- docs(companion): record TestFlight build 4280 in the app changelog
- fix(companion): drop the trace a command turn never wrote
- fix(companion): disclose each machine's settings under its own row
- fix(companion): keep a reader's place when the keyboard comes and goes
- fix(tui): Update the table-card test for the relocated display
- fix(shell): Drain exited-child output before reporting completion
- feat(gateway): reclaim the SQLite freelist once a fortnight
- perf(companion): Render only visible session turns
- fix(gateway): drop a retired column SQLite was refusing to drop
- feat(shell): raise the wait budget and cap to thirty minutes
- perf(gateway): Stop persisting values that readers can derive
- feat(python): Distribute the extension API as the vis-agent package
- chore(repo): Remove the fully completed TODO list
- docs(cli): Complete item 1 and record the unscheduled remainder
- test(bench): make the redaction test independent of the caller's environment
- docs(cli): record the TODO state after the doc and ranker work
- chore(repo): reformat every Clojure and Python source in place
- test(ci): Remove timing sensitivity from two tests on loaded runners
- test(ci): Provide missing espeak and pty-log test preconditions
- docs(cli): Document test-result keys
- fix(ci): Fix the test suite on both runners
- feat(companion): give providers the machine row and its slide
- feat(cli): give a helper's docstring a gist, a page and a search hit
- docs(repo): delete banner rules and labels that repeat the code
- docs(voice): trim manifest and JNI notes, drop the finished plan
- perf(companion): make a long live session scroll without stalling
- feat(voice): carry every Piper voice at the highest level published
- docs(docs): show how a tool page renders and how apropos previews it
- docs(cli): give every code verb in the core prompt its call shape
- fix(cli): answer the ask a model types, not the one the page assumes
- fix(persistance): bound the SQLite -wal sidecar with journal_size_limit
- fix(cli): saturate the three ranked fields together, not one by one
- fix(voice): pass sherpa a map compatible with the distributed native binary
- chore(docs): drop the session-id marker from the commit trailer
- fix(companion): rank machines only when multiple machines are available
- fix(companion): clear the app's selection lock when it must switch machines
- docs(voice): say why the progress callback is a deftype
- docs(cli): record what the tool pages answer today
- test(cli): follow the auto-title order to the Alibaba plan
- fix(cli): stamp the call proto for a tool that takes no arguments
- chore(tui): reformat the command suggestion namespace
- chore(cli): reformat three namespaces the formatter had drifted from
- feat(gateway): keep the human's star on the gateway, not the device
- feat(voice): recover from a failed engine without restarting Vis
- feat(cli): teach every tool page its call line and required keys
- perf(companion): stop the hidden sessions list polling the fleet
- fix(cli): sweep every unbounded ~/.vis directory, not just the logs
- feat(companion): swipe the image gallery instead of pressing arrows
- perf(companion): stop a keystroke re-rendering the hidden sessions list
- feat(companion): choose where a reply is spoken, and in which voice
- fix(cli): reclaim the sandbox's sockets, the third door onto a descriptor
- chore(lint): clear every ruff and reflection warning in the tree
- refactor(cli): reclaim every shim's host handles in one runtime registry
- feat(voice): render THIRD_PARTY_MODELS.md from the model manifest
- fix(cli): answer a bare apropos() with the listing's own shape
- chore(commits): minimal conventional commits that name their session
- feat(grep): exclude globs drop files from the content sweep
- A dropped PIL image gives its raster back
- The ASR archive names its direction
- Use descriptive names for voice assets
- Store voices per machine and support uploads from the app
- Fix iOS keyboard-safe companion modals
- Namespace skill slash commands
- Preserve the inherited trace during delayed transcript replacement
- Add three generated pocket-tts reference clips and support user-provided clips
- apropos: answer a row per hit, not a bare first line
- Vendor the MIT pocket-tts ONNX export code instead of cloning it
- Export pocket-tts ourselves and publish it in the assets pack
- Keep message progress visible while its POST request is pending
- A parked run's push asks the question, not which session
- Use Action needed for input-wait notifications and include the question in the body
- Rank documents on a stamped corpus instead of rebuilding it per call
- The session heading keeps its row when the notch pushes it down
- Distribute first-party assets only and use system eSpeak
- Use one line per machine row and put its address action in the swipe drawer
- bm25: extract the ranker and make it fast and shareable
- Reevaluate live-to-persisted transcript replacement on every reconciliation
- Probe provider routers concurrently to load Companion Providers settings
- apropos: rank with BM25F instead of ANDing terms
- Release the voice assets package with Ryan as the first optional voice
- Add local speech with licensed asset metadata, Piper voices and optional pocket-tts
- Expose speech over HTTP with /v1/sessions/:sid/speech, its job stream and features.speech
- voice: one registry for both directions, keyed by transcribe or synthesize
- Primitive math in the balancer's hot loops, and no boxed math left in the tree
- Fetch only this platform's sherpa-onnx native, and plan speech into voice.clj
- balance: seat a repaired delimiter where the replaced text had it
- voice: take upstream sherpa-onnx v1.13.5 and delete the ONNX Runtime pin
- providers: add the Alibaba Coding Plan and Token Plan endpoints
- Record pocket-tts acceptance and the distributed voice list in PLAN.md
- Plan speech output as an engine registry on upstream sherpa-onnx
- vis-agent: run the checkout it sits in when nothing is installed
- format: the delimiter repair is add-only there too
- cli: finish the vis -> vis-agent rename in text that tells you what to run
- Delimiter repair adds only: never delete a closer the edit wrote
- Run what is installed, never the checkout the command sits in
- Re-read a swiped row's offset every frame it claims to be open
- Remove the runtime selector: what is installed is what runs
- Refuse a delimiter repair that moves or retypes what the caller wrote
- Align TUI duration and ID badges to one right edge
- Remove the dev runtime: vis-agent installs and runs under ~/.vis
- Show call duration on every TUI result, including results without cards
- Record Companion TestFlight build 4179 in the app changelog
- Repair an edit's delimiters from the file, never from the fragment
- Select a machine address within its settings row
- Update marker tables after removing the duration marker
- Show tool-call duration in the TUI, as in Companion
- Handle failures in unattended warm-up loads
- Keep the direct push in the magit push transient (issue #144)
- Companion: move model-picker actions into its header and size the sheet to its content
- Fix #145: handle answers promoted from rows without content in Companion
- Fix #145: render completed answers once in TUI and Companion
- Every editor write is atomic, and a refused struct_patch batch is rolled back
- Resolve tool calls before helper return so callers receive values rather than thunks
- The gateway keeps "no AI provider" typed, so the TUI opens the dialog
- release: update release notes for v0.1.38

### Package changes

#### com.blockether/vis
- fix(shell): keep the output a pty child printed just before it exited (c162148a4)
- fix(shell): stop a pty child inheriting the parent's descriptors (da26cafe3)
- fix(ci): track the clj-kondo configs imported from dependencies (568592963)
- chore(release): v0.1.39 (fea04e0c1)
- fix(companion): read the artifact overlay after its bytes arrive (3f3288fdf)
- build(ci): build the macOS asset on a hosted runner, never a self-hosted one (12775d58f)
- feat(build): let native-image size its own builder heap, and measure it (4314130a0)
- fix(companion): put the image viewer's Save button in its header beside Close (6c07f93d4)
- fix(companion): shorten settings headers and close the final group border (7c7eebfad)
- fix(ci): make the hosted macOS fallback fit the free runner (fb7927c9c)
- fix(companion): raise the annotator composer above the keyboard (2141a57e1)
- feat(build): build the beta track on free hosted runners rather than the macOS builder (4430c7404)
- fix(companion): reconnect unreachable machines in the background outside the All view (1273b10b2)
- feat(build): stamp every native runtime with the commit that built it (c2abf4c10)
- fix(cli): resolve PIL colors by image mode and replace drawn pixels (52a215b56)
- fix(sandbox): answer two bands for an 'LA' image, as Pillow does (29fb1d4d1)
- docs(companion): record TestFlight build 4319 in the app changelog (380806099)
- fix(companion): brand the launch screen and name the Android channel (8088f819e)
- fix(companion): reopen a session where the reader stopped reading (b5eb54df3)
- fix(sandbox): read a paste mask's alpha band, not its blue channel (11879470e)
- fix(companion): Generate Android launcher and notification icons from the iOS source (a30ceb8f0)
- fix(companion): Fetch one session-list page when the list is unchanged (1a9f51080)
- fix(companion): tag Android alerts so the badge can clear (fe187409f)
- fix(sandbox): Allow attachment references in the block that created them (ed8777994)
- feat(companion): Set the app badge to the pending notification count (666fa4b03)
- fix(companion): Put an opened note's Save button in its header (cd2ba0705)
- fix(companion): Indicate operation state with a status dot (0ff682bd0)
- fix(companion): Describe the consequences in destructive-action confirmation (0aa7d76d9)
- feat(tui): Replace the speech toggle with voice conversation controls (3338a1d0c)
- fix(companion): keep a project folded once you have folded it (581ed57c9)
- fix(companion): Remove voice-section borders and the Off route (55cb6ff67)
- docs(docs): plan making every capability an extension of one contract (6ac932db4)
- refactor(contract): make the Python host an object, not a dict (137d00650)
- fix(companion): Remove the MCP header and move its action to the last list row (b71ab6bd8)
- feat(contract): give the host contract its own package (4cdcae1a4)
- fix(companion): Color the Providers action amber and unpin the blocked banner (41e8c3a3f)
- fix(companion): make single settings actions full-width and align status indicators (db909334e)
- fix(companion): preserve session-list position as machine data arrives (012df177e)
- fix(companion): resume live-session following when the reader reaches the end (1e79fb42c)
- fix(companion): use one notification action and reduce nested-header emphasis (94024bc92)
- feat(extensions): gate the Clojure host surface with a contract (82a3220ff)
- fix(companion): restore the Machines action and reduce emphasis on Providers (705a52029)
- fix(companion): limit the Providers header to its title and a short action label (6f0a5c0d0)
- refactor(loop): drop the native-tool leftovers from the one-tool wire (4647db9d9)
- fix(companion): add machine-panel borders and shorten header descriptions (4cd359424)
- feat(run-tests): give a test run ten minutes in every pack (f01b6e98a)
- feat(sandbox): give a Python block five minutes before the backstop (04be7c8eb)
- docs(python): write the package README example in the formatter's own shape (2d96a8bd4)
- feat(gateway): show sessions awaiting user input in the machine list (ec56d8347)
- ci(python): verify the Python package on the engine's minimum supported Python version (d85c63f4a)
- fix(python): dispatch the outside shell from the contract's own vocabulary (67d8ffcc8)
- feat(gateway): fold every window a fold_session key names (a9cf4dec3)
- perf(companion): fill pulled-in history sixteen segments a frame, not two (19ecbe5db)
- docs(companion): record TestFlight build 4280 in the app changelog (bad2fb19a)
- fix(companion): drop the trace a command turn never wrote (ce5caf195)
- fix(companion): disclose each machine's settings under its own row (936e3be55)
- fix(companion): keep a reader's place when the keyboard comes and goes (6b8787d45)
- fix(tui): Update the table-card test for the relocated display (dc0cc7852)
- fix(shell): Drain exited-child output before reporting completion (20f56cc4d)
- perf(companion): Render only visible session turns (e5ec15679)
- feat(shell): raise the wait budget and cap to thirty minutes (04225aea2)
- perf(gateway): Stop persisting values that readers can derive (77587a196)
- feat(python): Distribute the extension API as the vis-agent package (93e379fa0)
- chore(repo): Remove the fully completed TODO list (81bc8f91d)
- docs(cli): Complete item 1 and record the unscheduled remainder (155bb8094)
- test(bench): make the redaction test independent of the caller's environment (8b83864e2)
- docs(cli): record the TODO state after the doc and ranker work (27af056d8)
- chore(repo): reformat every Clojure and Python source in place (2770d1cb5)
- test(ci): Remove timing sensitivity from two tests on loaded runners (65b83f977)
- test(ci): Provide missing espeak and pty-log test preconditions (886b34bac)
- docs(cli): Document test-result keys (98cda9046)
- fix(ci): Fix the test suite on both runners (0403732e6)
- feat(companion): give providers the machine row and its slide (21ec0d43a)
- feat(cli): give a helper's docstring a gist, a page and a search hit (851ac835f)
- docs(repo): delete banner rules and labels that repeat the code (39eeb1718)
- docs(voice): trim manifest and JNI notes, drop the finished plan (6ff7b063e)
- perf(companion): make a long live session scroll without stalling (e43f74c0d)
- feat(voice): carry every Piper voice at the highest level published (6183aff27)
- docs(docs): show how a tool page renders and how apropos previews it (ebf0441cd)
- docs(cli): give every code verb in the core prompt its call shape (b2a63f670)
- fix(cli): answer the ask a model types, not the one the page assumes (84140ba94)
- fix(cli): saturate the three ranked fields together, not one by one (ae1f3f45a)
- fix(voice): pass sherpa a map compatible with the distributed native binary (24ea302b0)
- chore(docs): drop the session-id marker from the commit trailer (898dc0e4a)
- fix(companion): rank machines only when multiple machines are available (f55919ee5)
- fix(companion): clear the app's selection lock when it must switch machines (7670b6908)
- docs(voice): say why the progress callback is a deftype (297b36c4d)
- docs(cli): record what the tool pages answer today (e39420f10)
- test(cli): follow the auto-title order to the Alibaba plan (191551d7a)
- fix(cli): stamp the call proto for a tool that takes no arguments (4192065fe)
- chore(cli): reformat three namespaces the formatter had drifted from (63cac8ce9)
- feat(gateway): keep the human's star on the gateway, not the device (da626a28c)
- feat(voice): recover from a failed engine without restarting Vis (736fcb865)
- feat(cli): teach every tool page its call line and required keys (4eb49268f)
- perf(companion): stop the hidden sessions list polling the fleet (110112ccc)
- fix(cli): sweep every unbounded ~/.vis directory, not just the logs (4f611f7e5)
- feat(companion): swipe the image gallery instead of pressing arrows (d9956d02a)
- perf(companion): stop a keystroke re-rendering the hidden sessions list (7dfd4e915)
- feat(companion): choose where a reply is spoken, and in which voice (13e72b9a5)
- fix(cli): reclaim the sandbox's sockets, the third door onto a descriptor (ca68b2335)
- chore(lint): clear every ruff and reflection warning in the tree (f5ed3ed5d)
- refactor(cli): reclaim every shim's host handles in one runtime registry (d483ce291)
- feat(voice): render THIRD_PARTY_MODELS.md from the model manifest (12608da39)
- fix(cli): answer a bare apropos() with the listing's own shape (0e63625aa)
- chore(commits): minimal conventional commits that name their session (4841cc984)
- feat(grep): exclude globs drop files from the content sweep (900411403)
- A dropped PIL image gives its raster back (49d20b6cf)
- The ASR archive names its direction (b584a7fd7)
- Use descriptive names for voice assets (b1f159997)
- Store voices per machine and support uploads from the app (ee7adde58)
- Fix iOS keyboard-safe companion modals (46ed794b3)
- Namespace skill slash commands (c947be7be)
- Preserve the inherited trace during delayed transcript replacement (ef344cc60)
- Add three generated pocket-tts reference clips and support user-provided clips (faaad441f)
- apropos: answer a row per hit, not a bare first line (5e3ad668a)
- Vendor the MIT pocket-tts ONNX export code instead of cloning it (9be9db401)
- Export pocket-tts ourselves and publish it in the assets pack (dce9af64b)
- Keep message progress visible while its POST request is pending (6d9db565d)
- A parked run's push asks the question, not which session (e5d640de6)
- Use Action needed for input-wait notifications and include the question in the body (d05986a09)
- Rank documents on a stamped corpus instead of rebuilding it per call (d12f581b7)
- The session heading keeps its row when the notch pushes it down (ba1c32522)
- Distribute first-party assets only and use system eSpeak (2f9e2c1a2)
- Use one line per machine row and put its address action in the swipe drawer (957f37054)
- bm25: extract the ranker and make it fast and shareable (1d36ba9bd)
- Reevaluate live-to-persisted transcript replacement on every reconciliation (bcf95fcb2)
- Probe provider routers concurrently to load Companion Providers settings (7193aa3a9)
- apropos: rank with BM25F instead of ANDing terms (84b53c5d8)
- Release the voice assets package with Ryan as the first optional voice (a939800c5)
- Add local speech with licensed asset metadata, Piper voices and optional pocket-tts (19c5655a8)
- Expose speech over HTTP with /v1/sessions/:sid/speech, its job stream and features.speech (a5864247a)
- voice: one registry for both directions, keyed by transcribe or synthesize (40c9d2464)
- Primitive math in the balancer's hot loops, and no boxed math left in the tree (7c40a20c3)
- Fetch only this platform's sherpa-onnx native, and plan speech into voice.clj (4442a2df0)
- balance: seat a repaired delimiter where the replaced text had it (08142bded)
- voice: take upstream sherpa-onnx v1.13.5 and delete the ONNX Runtime pin (f99eaee39)
- providers: add the Alibaba Coding Plan and Token Plan endpoints (25f540fb7)
- Record pocket-tts acceptance and the distributed voice list in PLAN.md (4e98cbd64)
- Plan speech output as an engine registry on upstream sherpa-onnx (54a0353c8)
- vis-agent: run the checkout it sits in when nothing is installed (d7af0c84b)
- format: the delimiter repair is add-only there too (5edf44475)
- cli: finish the vis -> vis-agent rename in text that tells you what to run (ec7ce2942)
- Delimiter repair adds only: never delete a closer the edit wrote (28636b45c)
- Run what is installed, never the checkout the command sits in (b92a16d43)
- Re-read a swiped row's offset every frame it claims to be open (6bea3d606)
- Remove the runtime selector: what is installed is what runs (cf3ffd751)
- Refuse a delimiter repair that moves or retypes what the caller wrote (53ca5ef96)
- Remove the dev runtime: vis-agent installs and runs under ~/.vis (b7c4b29b3)
- Record Companion TestFlight build 4179 in the app changelog (f324ec589)
- Repair an edit's delimiters from the file, never from the fragment (1c55f10b2)
- Select a machine address within its settings row (258f80c47)
- Handle failures in unattended warm-up loads (3deb6f0df)
- Companion: move model-picker actions into its header and size the sheet to its content (d6e9309f1)
- Fix #145: handle answers promoted from rows without content in Companion (fa2a29c36)
- Fix #145: render completed answers once in TUI and Companion (c70b46431)
- Every editor write is atomic, and a refused struct_patch batch is rolled back (12d2ad319)
- Resolve tool calls before helper return so callers receive values rather than thunks (2be4b0701)
- The gateway keeps "no AI provider" typed, so the TUI opens the dialog (eefc71c0a)
- release: update release notes for v0.1.38 (6b2f66de5)

#### com.blockether/vis-channel-tui
- feat(tui): Replace the speech toggle with voice conversation controls (3338a1d0c)
- feat(gateway): show sessions awaiting user input in the machine list (ec56d8347)
- fix(tui): Update the table-card test for the relocated display (dc0cc7852)
- perf(gateway): Stop persisting values that readers can derive (77587a196)
- test(ci): Remove timing sensitivity from two tests on loaded runners (65b83f977)
- fix(ci): Fix the test suite on both runners (0403732e6)
- docs(repo): delete banner rules and labels that repeat the code (39eeb1718)
- chore(tui): reformat the command suggestion namespace (10296499f)
- Namespace skill slash commands (c947be7be)
- Primitive math in the balancer's hot loops, and no boxed math left in the tree (7c40a20c3)
- cli: finish the vis -> vis-agent rename in text that tells you what to run (ec7ce2942)
- Align TUI duration and ID badges to one right edge (7a8be54e8)
- Show call duration on every TUI result, including results without cards (7ac776bec)
- Update marker tables after removing the duration marker (f4636de51)
- Show tool-call duration in the TUI, as in Companion (4c98c7479)
- Keep the direct push in the magit push transient (issue #144) (ec6eaaa70)
- Fix #145: render completed answers once in TUI and Companion (c70b46431)
- The gateway keeps "no AI provider" typed, so the TUI opens the dialog (eefc71c0a)

#### com.blockether/vis-foundation-bridge
- fix(ci): Fix the test suite on both runners (0403732e6)
- docs(repo): delete banner rules and labels that repeat the code (39eeb1718)
- feat(cli): teach every tool page its call line and required keys (4eb49268f)

#### com.blockether/vis-foundation-search
- refactor(loop): drop the native-tool leftovers from the one-tool wire (4647db9d9)
- fix(ci): Fix the test suite on both runners (0403732e6)
- docs(repo): delete banner rules and labels that repeat the code (39eeb1718)
- feat(cli): teach every tool page its call line and required keys (4eb49268f)

#### com.blockether/vis-foundation-voice
- feat(tui): Replace the speech toggle with voice conversation controls (3338a1d0c)
- test(ci): Provide missing espeak and pty-log test preconditions (886b34bac)
- docs(repo): delete banner rules and labels that repeat the code (39eeb1718)
- docs(voice): trim manifest and JNI notes, drop the finished plan (6ff7b063e)
- feat(voice): carry every Piper voice at the highest level published (6183aff27)
- fix(voice): pass sherpa a map compatible with the distributed native binary (24ea302b0)
- feat(voice): recover from a failed engine without restarting Vis (736fcb865)
- chore(lint): clear every ruff and reflection warning in the tree (f5ed3ed5d)
- feat(voice): render THIRD_PARTY_MODELS.md from the model manifest (12608da39)
- The ASR archive names its direction (b584a7fd7)
- Use descriptive names for voice assets (b1f159997)
- Add three generated pocket-tts reference clips and support user-provided clips (faaad441f)
- Vendor the MIT pocket-tts ONNX export code instead of cloning it (9be9db401)
- Export pocket-tts ourselves and publish it in the assets pack (dce9af64b)
- Distribute first-party assets only and use system eSpeak (2f9e2c1a2)
- Release the voice assets package with Ryan as the first optional voice (a939800c5)
- Add local speech with licensed asset metadata, Piper voices and optional pocket-tts (19c5655a8)
- voice: one registry for both directions, keyed by transcribe or synthesize (40c9d2464)
- Fetch only this platform's sherpa-onnx native, and plan speech into voice.clj (4442a2df0)
- voice: take upstream sherpa-onnx v1.13.5 and delete the ONNX Runtime pin (f99eaee39)

#### com.blockether/vis-language-clojure
- refactor(loop): drop the native-tool leftovers from the one-tool wire (4647db9d9)
- feat(run-tests): give a test run ten minutes in every pack (f01b6e98a)
- feat(shell): raise the wait budget and cap to thirty minutes (04225aea2)
- fix(ci): Fix the test suite on both runners (0403732e6)
- docs(repo): delete banner rules and labels that repeat the code (39eeb1718)
- balance: seat a repaired delimiter where the replaced text had it (08142bded)
- format: the delimiter repair is add-only there too (5edf44475)
- Delimiter repair adds only: never delete a closer the edit wrote (28636b45c)
- Refuse a delimiter repair that moves or retypes what the caller wrote (53ca5ef96)
- Repair an edit's delimiters from the file, never from the fragment (1c55f10b2)

#### com.blockether/vis-language-python
- feat(run-tests): give a test run ten minutes in every pack (f01b6e98a)
- fix(ci): Fix the test suite on both runners (0403732e6)
- docs(repo): delete banner rules and labels that repeat the code (39eeb1718)

#### com.blockether/vis-language-typescript-bun
- fix(ci): Fix the test suite on both runners (0403732e6)
- docs(repo): delete banner rules and labels that repeat the code (39eeb1718)

#### com.blockether/vis-persistance-sqlite
- fix(sandbox): Allow attachment references in the block that created them (ed8777994)
- feat(gateway): reclaim the SQLite freelist once a fortnight (9e2d5c230)
- fix(gateway): drop a retired column SQLite was refusing to drop (2c4e59ee1)
- perf(gateway): Stop persisting values that readers can derive (77587a196)
- fix(ci): Fix the test suite on both runners (0403732e6)
- docs(repo): delete banner rules and labels that repeat the code (39eeb1718)
- fix(persistance): bound the SQLite -wal sidecar with journal_size_limit (e0aa37591)
- feat(gateway): keep the human's star on the gateway, not the device (da626a28c)
- Primitive math in the balancer's hot loops, and no boxed math left in the tree (7c40a20c3)
- cli: finish the vis -> vis-agent rename in text that tells you what to run (ec7ce2942)

#### com.blockether/vis-provider-alibaba
- fix(ci): Fix the test suite on both runners (0403732e6)
- docs(repo): delete banner rules and labels that repeat the code (39eeb1718)
- providers: add the Alibaba Coding Plan and Token Plan endpoints (25f540fb7)

#### com.blockether/vis-provider-anthropic
- fix(ci): Fix the test suite on both runners (0403732e6)
- Primitive math in the balancer's hot loops, and no boxed math left in the tree (7c40a20c3)

#### com.blockether/vis-provider-github-copilot
- fix(ci): Fix the test suite on both runners (0403732e6)
- docs(repo): delete banner rules and labels that repeat the code (39eeb1718)
- Primitive math in the balancer's hot loops, and no boxed math left in the tree (7c40a20c3)

#### com.blockether/vis-provider-openai-codex
- fix(ci): Fix the test suite on both runners (0403732e6)
- docs(repo): delete banner rules and labels that repeat the code (39eeb1718)
- Primitive math in the balancer's hot loops, and no boxed math left in the tree (7c40a20c3)
- cli: finish the vis -> vis-agent rename in text that tells you what to run (ec7ce2942)

#### com.blockether/vis-provider-opencode-go
- fix(ci): Fix the test suite on both runners (0403732e6)
- docs(repo): delete banner rules and labels that repeat the code (39eeb1718)

#### com.blockether/vis-provider-openrouter
- fix(ci): Fix the test suite on both runners (0403732e6)
- docs(repo): delete banner rules and labels that repeat the code (39eeb1718)

#### com.blockether/vis-provider-standard
- fix(ci): Fix the test suite on both runners (0403732e6)

#### com.blockether/vis-provider-zai
- fix(ci): Fix the test suite on both runners (0403732e6)
- docs(repo): delete banner rules and labels that repeat the code (39eeb1718)



### Added
- Credit every model the built-in voice service can install in `THIRD_PARTY_MODELS.md`, generated from the manifest
- Select reply speech on this device or the responding machine and choose a voice. Fall back to device speech when remote speech is unavailable.
- Show listening and speech capabilities in machine settings, including model download progress, selected engine, missing-component errors and retry controls.
- Add vis-agent speech say and speech transcribe commands for local synthesis and transcription checks.
- Add LJ (en-US), an automatically downloaded voice trained from scratch on public-domain recordings.
- Mark sessions waiting for input as INPUT NEEDED and sort them first. Highlight their TUI tabs and rows in amber and send a phone notification.
- Add TUI voice conversation mode with C-x b for the current tab. Speak new replies and automatically send dictated input; activating the microphone stops playback.
- Count pending notifications across machines in the app badge. Reading a session removes its alerts from that count.
- Record the source commit in native runtimes so vis-agent runtime can identify build age and source differences without executing the binary.
- Add the beta update track with rolling builds from passing main commits. --track stable returns to releases; updates never switch tracks implicitly.

### Changed
- No release depends on a machine of ours being awake: the macOS ARM64 asset builds on GitHub's free hosted Apple-silicon runner, no workflow names a self-hosted label any more, and the builder shrinks the build to fit that machine instead of asking for a heap it does not have
- Commits are `type(scope): summary` with a body of at most six WHY lines and a mandatory `Vis-Session: <uuid>` trailer
- Move /v1/voice/model and /v1/speech/model from session scope to machine scope.
- Use each Piper speaker's highest published quality model, including Cori high. Quality levels are separately trained models, not runtime settings.
- Make reply speech a per-conversation client mode rather than a machine-wide feature toggle. The machine synthesizes speech when requested.

### Fixed
- Keep document comment composers above the keyboard in all clients by using the keyboard-resized app layout. Indicate selected passages with background color only; remove the duplicate side marker and quotation.
- Replace Capacitor launch screens with the Vis logo on the app background. Use iOS system launch-screen configuration rather than a storyboard to avoid image-size failures on large screens.
- Create an Android Answers notification channel at launch rather than using Firebase's Miscellaneous fallback, allowing users to configure answer alerts separately.
- Use mask alpha, grayscale or bitmap values in sandbox Pillow paste operations rather than the blue channel. Reject unsupported mask modes and support LA image fills.
- Regenerate Android launcher images from the iOS source to match its colors and alpha, removing the double-applied transparency.
- Use a monochrome Vis notification icon with teal tint on Android instead of Firebase's fallback bell.
- Tag Android notifications by session so reading a session removes its delivered alerts and clears the launcher dot after the last alert.
- Reduce Companion typing and scrolling work: hidden session lists do not rerender or poll, reading position persists once per gesture and streaming updates rerender only the active step.
- Render only visible session turns and preserve measured heights for skipped content. A 24-turn scrolling test improves from 104 ms to 17 ms per frame without shifting content.
- Preserve the exact historical reading position when tapping the transcript dismisses the keyboard.
- Start history rendering at sixteen segments and triple the batch while frames remain within budget. A 20,000-node history loads with syntax highlighting in 1.8 seconds rather than 6.7 seconds.
- Resume following when readers reach the end they targeted, even if a live turn grows during scrolling. Preserve earlier rendered steps so readers in history are not displaced.
- Preserve the top visible session row while machine responses and history pages arrive independently.
- Retry failed speech-engine loads on the next use and allow model-download retries. Failed recordings no longer block later recordings.
- Register sherpa JNI callback and generation-option classes in native images so installed binaries can synthesize and transcribe speech.
- Render /reload and shell-command turns as their responses rather than as Python source with a result card.
- A project you fold stays folded: the sessions list opens the project at the top of a machine and leaves every other one as you last left it, through opening a session, coming back, and relaunching the app — a search still shows what it matched, fold or no fold
- Place destructive-action explanations and confirmation choices inside one error-styled container for provider, machine and session removal.
- Move document Save beside Close in the header and report the saved revision there. Remove the lower save strip, adding 53 px of document space.
- Poll only the first session-list page and retain existing rows when ordering is unchanged. For 1,192 sessions, polling decreases from twelve requests to one every ten seconds without rebuilding filters, sorting or scroll position.
- Save reading position on session exit and restore it after rendering enough history. Ignore opening-time scroll events; if the saved position is unavailable, open the newest turn and resume following.
- Represent LA images as two channels consistently in pixels, bytes, split and histograms. Reject invalid merge band counts and preserve grayscale when adding alpha.
- Resolve sandbox Pillow colors according to image mode, initialize transparent images correctly, replace pixels when drawing with alpha and pack monochrome bitmap bytes. Verify behavior against Pillow 12.1.1 in 216 cases.

## [v0.1.38] - 2026-08-14

### Changed
- Release v0.1.38
- Close row action drawers immediately instead of animating them
- Pin svar 0.7.117 to support GLM-5.3 routing and GLM reasoning levels
- Restore a session's helpers through the rewrite that defined them
- List addresses with actions in each row's swipe drawer
- Unregister this device when forgetting a machine
- Record Companion TestFlight build 4159 in the app changelog
- The slide is back on both lists, and it stops closing the row it just opened
- Make notifications machine-specific and ensure Disconnect completes
- Cross-validate the peer plan against the runtime and fix what it cited wrong
- Record Companion TestFlight build 4154 in the app changelog
- Document fold_session(key, gist) in the core prompt
- Restore the plan for communication between peer sessions
- Stop patch growing a blank line the caller never asked for
- fold_session takes a string range grammar
- Show row actions directly and use a single-line Machines header
- TUI: write a plan's name once in the limits summary
- Pin svar 0.7.116 so a declined retry states its reason
- Native release: name the precondition the macOS runner override needs
- OpenCode Go: report live 5h/7d/30d quotas from /zen/go/v1/usage
- Make patch take one file's whole batch of anchored edits
- Show machine actions as text in the associated settings row
- Carry svar's stream-finalization evidence into the fatal provider log
- The composer height test declares its observer field instead of a constructor parameter property
- Recalculate composer height when its width changes, not only on typing
- The write that records a turn's outcome survives the payload it was given
- release: update release notes for v0.1.37

### Package changes

#### com.blockether/vis
- Release v0.1.38 (e686fb2d3)
- Close row action drawers immediately instead of animating them (e56eafbee)
- Pin svar 0.7.117 to support GLM-5.3 routing and GLM reasoning levels (11ebcf482)
- Restore a session's helpers through the rewrite that defined them (92ca7349b)
- List addresses with actions in each row's swipe drawer (0c8997098)
- Unregister this device when forgetting a machine (c4a37c91c)
- Record Companion TestFlight build 4159 in the app changelog (91668ea90)
- The slide is back on both lists, and it stops closing the row it just opened (09ad53d9c)
- Make notifications machine-specific and ensure Disconnect completes (c5487390d)
- Cross-validate the peer plan against the runtime and fix what it cited wrong (b3130f92a)
- Record Companion TestFlight build 4154 in the app changelog (4c32f0ea6)
- Document fold_session(key, gist) in the core prompt (eefd08947)
- Restore the plan for communication between peer sessions (a80a5a898)
- Stop patch growing a blank line the caller never asked for (40c9ec904)
- fold_session takes a string range grammar (57d09f967)
- Show row actions directly and use a single-line Machines header (5a718178b)
- TUI: write a plan's name once in the limits summary (6be874415)
- Pin svar 0.7.116 so a declined retry states its reason (125d0e4d0)
- Native release: name the precondition the macOS runner override needs (28aca9751)
- Make patch take one file's whole batch of anchored edits (22b36784f)
- Show machine actions as text in the associated settings row (02aae91a3)
- Carry svar's stream-finalization evidence into the fatal provider log (b4a7ae7b6)
- The composer height test declares its observer field instead of a constructor parameter property (7c43ff0c7)
- Recalculate composer height when its width changes, not only on typing (ca6a5aa81)
- The write that records a turn's outcome survives the payload it was given (b824b706d)
- release: update release notes for v0.1.37 (92c7b024b)

#### com.blockether/vis-channel-tui
- TUI: write a plan's name once in the limits summary (6be874415)

#### com.blockether/vis-language-clojure
- Make patch take one file's whole batch of anchored edits (22b36784f)

#### com.blockether/vis-persistance-sqlite
- The write that records a turn's outcome survives the payload it was given (b824b706d)

#### com.blockether/vis-provider-opencode-go
- OpenCode Go: report live 5h/7d/30d quotas from /zen/go/v1/usage (93fe630af)



### Changed
- Show list-row actions at the trailing edge without swipe drawers, overflow menus or a separate action strip.
- Limit the Machines header to its title and Add a machine action, removing repeated addresses and instructions.
- `fold_session(key, gist)` takes a key and a gist and nothing else: the key is a string — `"t2/i5"` one step, `"t2"` a whole turn, `"t2/i1-i9"` a range, `"-t2/i9"` everything through it, `"t2/i5-"` everything since it, commas union several

### Fixed
- Require explicit Connect before registering notifications for a newly paired machine. Unanswered switches no longer count as consent.
- Revoke notification registrations identified by relay grants even when no OS token is available. A failed revocation does not prevent revoking the other registration.
- Forgetting a machine takes this device off it — the machine kept the device row and went on notifying, and the forget itself was what made that permanent, since a machine that is no longer paired is never swept again; the revocation it is owed is now kept and retried until that machine accepts it

## [v0.1.37] - 2026-08-14

### Changed
- Release v0.1.37
- Label the notification action rather than repeating the current state
- Complete only the matching turn, preserve its rendered answer and refetch a short transcript

### Package changes

#### com.blockether/vis
- Release v0.1.37 (fbca3dd3a)
- Label the notification action rather than repeating the current state (22f5e2b7a)
- Complete only the matching turn, preserve its rendered answer and refetch a short transcript (b20892310)



### Added
- The C-x g status buffer lists the project, nested Git repositories and read-write repositories declared in workspace.filesystem. Each repository has a branch/count header and independent actions under the cursor. Clean repositories collapse to their header. Display count is unlimited; bounded discovery reports scan truncated when incomplete.
- `jail.environment` selects `declared` or `inherit` for child environments. The default includes project dotenv values, environment declarations and a non-secret basic allowlist. Inherit includes ambient values, including secrets, without changing other confinement. Variables that could interfere with jail initialization remain rejected.
- Add Trim to the Companion image viewer. Crop the visible region at original resolution with annotations flattened into it; drawing, Copy, Share and Use edit then use the crop. Undo trim restores the full image.

### Changed
- Replace the notification token list with a device-to-machine connection row and switch. Show Checking, Connected or Not connected consistently for APNs, FCM and Web Push. OS-disabled permissions are not reported as connected; iOS offers a system Settings link.
- Copy session IDs as `vis_session_id#<uuid>` from TUI and Companion. `read_session` and `get_session` accept this marked form directly; introspection instructions describe it.
- Use one Companion microphone control: tap to activate the current mode and hold for 450 ms to switch between dictation and voice conversation. Right-click and Shift+Enter also switch modes. Remove separate mode and exit controls. Exiting releases audio, recordings, speech, queued utterances and leases. Entering conversation mode enables it; the next tap starts recording. Icons and accessible names identify the mode and gesture.
- Set the JVM maximum heap to `-Xmx5g` instead of 75% of host RAM. This gives concurrent GC and memory-pressure thresholds a consistent limit across machines rather than allowing a roughly 27 GiB maximum on a 48 GB host.
- Allow comma-separated or repeated Android --track values, defaulting to internal,alpha,beta. Assign the build to all selected tracks in one transactional Play edit. Production remains explicit; reject multi-track staged rollouts before building.
- Distribute iOS releases to internal TestFlight groups and the public group after Beta App Review by default. --audience internal restricts distribution to the team. Validate the audience before archiving. Product release tags target tester channels in both stores rather than Android beta alone.
- Discover tester channels from the stores with --track all and --audience all. Play updates all discovered non-production tracks in one edit and validates names before building. TestFlight assigns external groups and internal groups that need explicit assignment. Both GitHub workflows use all.
- Use paths to select tests in every language. Clojure maps test files, source files and directories to test namespaces. Remove ns, namespace and namespaces selectors and explicitly reject the old options rather than running the full suite.
- Select individual tests with `<path>::<test-name>`. Keep each name paired with its file; Clojure maps source names to test namespaces and accepts pathless var names. Remove Clojure only and Bun filter options. Python forwards node IDs to pytest and uses -k for pathless names; the whole-file GraalPy runner rejects individual-test selection and recommends the project environment.
- Make language packs return pass, fail, errored, command and is_pass directly. Remove shared result-name translation so each pack applies its runner's count semantics. Python call options use environment; configuration uses python.runner. Remove runner/interpreter call aliases.
- Rename session_state to read_session, sessions to list_sessions and session_fold to fold_session, without aliases. Add get_session for one descriptor without a transcript. Replace list_sessions' channel filter with search, using the same title/request/reply/thinking ranking as TUI and Companion. Results include rank, match flags and request/reply snippets.
- Android voice capture now opens a connected Bluetooth headset's HFP/SCO microphone before
  WebView starts recording, then restores the normal audio route when recording ends.
- Voice-conversation playback on Android now uses the system text-to-speech engine when WebView
  does not expose the Web Speech API.
- Voice conversation requests the spoken projection for an idle session as well as a queued one;
  previously the usual idle path returned only the full on-screen answer.
- Prepare `vis-foundation-bridge` for Bridge 0.3: migrate the project profile and policy to the
  reduced YAML schema, recognize every 0.3 profile filename, preserve exact validation paths, and
  keep malformed Bridge configuration from crashing ordinary filesystem access.
- Allow branch-dispatched Native Release dry runs to build the image, stage the bundle and run smoke/native tests without publishing. Only v* refs publish artifacts.
- Move macOS arm64 native releases to GitHub-hosted macos-26 and remove the self-hosted runner. Use a 14 GiB maximum / 2 GiB initial heap with ParallelGC and swap for the 3-core, 7 GiB runner; log resource measurements. Keep VIS_MACOS_ARM64_RUNNER as an optional hosted-runner override. Cache dependencies and smoke-test the gateway; manual release builds remain available on Macs with at least 32 GB RAM.
- Remove shell stderr and stderr_omitted_chars fields and the STDERR card section (issue #137). Pty commands and the internal blocking runner merge stdout and stderr into one output stream.
- The agent prompt and the shell docstrings spell the keystroke method `sh.type("y")`, never a
  bare `sh.type()` (issue #137): it SENDS text and its argument is required, so the old spelling
  among the status accessors raised a `TypeError` for anyone who followed it.
- The process-jail doc page is `jail.md` ("Process jail & egress"), not `sandbox.md`: in this
  repo *sandbox* now names only the in-process GraalPy sandbox, and *jail* names OS confinement —
  the same split the config keys and `session["access"]` already use. Every in-tree link moved
  with it.
- Require one options map for grep and struct_nodes, also accepting equivalent keyword arguments. Remove positional forms and report the canonical call shape when rejected.
- Expand /<name> into a skill reference, task, project and resource paths rather than the full skill text. The model reads doc(name) if the instructions are not already present. Repeated skill expansion is stateless.
- Load workspace .env and .env.local by default for shells, managed REPLs, tests and Python extensions. Resolve environment declarations before dotenv and startup environment values. Use declarations for renames, keychain items, helper commands and explicit ambient access.
- Include project dotenv values in confined child environments while keeping ambient operator variables denied by default. Reject unsafe process-initialization variables from dotenv and declarations alike.

- Use jail for confinement terminology. Session access reports is_jailed; workspace copies report isolated instead of sandbox. Reserve sandbox for the Python execution environment.

### Removed
- Remove top-level sandbox and filesystem configuration aliases. Require jail.enabled and jail.filesystem and reject obsolete keys during configuration loading.
- Remove jail.env. Declare variables in environment instead, using source maps such as `CI: {env: CI}`. Confined children still omit undeclared ambient variables and reject unsafe process-initialization names.
- `extensions.env-passthrough`, a third list of the same names: `extensions` was never a valid
  top-level config key, so the block was rejected before anything could read it.
- Remove the skill operation and activation state. Use apropos to discover skills and doc(name) to read their full instructions. Prompt discovery still includes each skill's name, description and project.
- The `git` tool. There is no model-facing Git schema, no `git` binding in the sandbox and no
  `foundation-git` extension: a Git command is an ordinary `shell` command, run by the same
  jail, capture and timeout as everything else. Workspace Git FACTS (footer status, environment
  block, file picker) and the TUI Magit surface are unchanged.
- Disable automatic outbox capture and remove VIS_OUTBOX from sandbox environments. Temporary files remain writable but are no longer collected as artifacts; use attach explicitly. Retain tested capture support behind mpl-capture/incidental-capture-enabled?.

### Fixed
- Accept complete cat, grep and struct_index anchor rows by stripping the display separator and text before parsing the hash. Previously, including the line text caused valid printed anchors to fail. Replacement text containing a separator remains literal.
- Honor supported requests, httpx and urllib3 TLS options instead of silently discarding them (issue #141). Preserve ssl, select and selectors imports; only asyncio still uses import rewriting. Emit the standard warning for unverified requests.
- Handle string, bytes and PathLike certificate paths consistently, respect configured CA-bundle environment variables unless trust_env is disabled, and preserve SSL/configuration error types. Apply TLS version bounds, expose create_urllib3_context and explicitly reject unsupported options rather than ignoring them.
- Ignore default/fallback provider and model selections in committed project vis.yml/vis.yaml, with a warning directing users to personal configuration. Retain those settings in global config, machine state and gitignored project overlays (issue #140).
- Initialize Lanterna TTYDeviceControl at native runtime rather than build time. This avoids unusable foreign-function handles and startup crashes in v0.1.33–v0.1.35; use registered termios support or Lanterna's stty fallback.
- Add :image-nses to extension manifests for namespaces resolved by name. Compile them into native images without eagerly loading them during discovery. Add reachability tests to detect omitted TUI, SQLite and voice namespaces.
- Share Android JDK discovery between release preflight and build through scripts/jdk.mjs. Require stock JDK 21, including SDKMAN installations, and reject GraalVM because its jlink is incompatible with AGP JdkImageTransform.

- Test the pty bridge with a real pseudo-terminal running cat. Cover replay, live output and typed-input echo rather than only a listener/send stub.

- Include missing built-in extension namespaces in native build initialization and test the list against runtime discovery. This fixes startup failures caused by missing introspection and shim classes.

- Restore Linux native releases by omitting Lanterna FFM TTY downcall registration, avoiding the TUI smoke-test SIGSEGV seen in v0.1.33–v0.1.35. Linux uses Lanterna's stty fallback, as through v0.1.32; macOS retains native calls.

- Report the push relay before Web Push in capabilities so automatic VAPID configuration does not hide the native provider. Route browser devices through Web Push rather than reporting an unsupported platform.
- Store a Var rather than a function value in the provider router-rebuild hook so namespace reloads use the current implementation.
- Keep pasta diagnostics out of jailed command output by using --quiet and a process-specific log file under ~/.vis/logs.

- Preserve JVM interruption across best-effort catch blocks in process, Git, gateway, credential, jail and MCP operations. cancellation/preserve-interrupt! restores the flag after InterruptedException but not CancellationException. The MCP listener exits on interruption.
- The prompt's Clojure `run_tests` note said the opposite of what the runner does. It claimed the
  managed REPL does "NOT reload namespaces automatically" and told a session to reload every
  changed *test* namespace, while the runner already `(require … :reload)`s (or `load-file`s)
  every namespace it RUNS — and never their dependencies. Proven at runtime: a poisoned Var in a
  test namespace came back restored from a run, the poisoned Var in the production namespace that
  test requires did not. The prompt line, `run-form`'s docstring and the repo guidance now name
  the real trap: a changed PRODUCTION namespace keeps the Vars the reused REPL already holds.
- Restore the interrupt flag when shell usage sampling is interrupted, returning no measurement. Cancelled sh.wait calls now stop rather than continuing to their deadline.
- Remove the obsolete tool_name lookup, SessionArtifact.tool field and related screen-reader caption branch from the artifact gallery. Retain turn and iteration provenance.
- Make capfd capture actual file descriptors in the sandbox pytest shim (issue #138), including os.write, C-level and child-process output. Drain redirected pipes during the test, include captured bytes in CaptureResult and replay unread output on failure. capsys remains stream-only.
- Correct documented language and structural-tool calls to match runtime contracts: explicit language options, paths versus path, edit batches, Python True and one-options-map calls. Add a corpus test for every doc/apropos document.
- Include failed Python test identities and messages in structured results. The project runner reads pytest JUnit XML; the GraalPy runner converts per-test records. Truncate output in the middle to retain the session header, failure details and summary, reporting the omitted character count (issue #136).
- Accept PIL images directly in attach, alongside paths, bytes and matplotlib figures. Use JPEG for .jpg filenames with compatible mode conversion and lossless PNG otherwise. Reject unsupported source types explicitly rather than interpreting their repr as a missing path.

## [v0.1.35] - 2026-08-09

### Changed
- Release v0.1.35
- A wait is ONE budget for the whole batch, not one per command
- Drop README library packaging note
- Trim README install and runtime prose
- Simplify README install section
- Name the one shell tool `shell`
- Document raw results for apropos groups and sandbox operations
- Make `wait` the only difference between a run and a background shell
- Serve the whole session's artifacts from a metadata index
- PLAN: name Phase 5 by its commit
- Make every run a handle: a timeout is a wait that expired
- Stop forcing deferred work at namespace load, which native-image runs on the builder
- PLAN: name Phase 4 by its commit
- Give background shells log files and byte-offset cursors
- Paginate the displayed project list rather than the gateway's result window
- Delete the project-wide rename
- Apply :fs/access checks to struct_rename
- release: update release notes for v0.1.34
- Record what a host map actually looks like in the sandbox

### Package changes

#### com.blockether/vis
- Release v0.1.35 (165edb397)
- A wait is ONE budget for the whole batch, not one per command (cdcfe21e8)
- Drop README library packaging note (9bdbc1cf7)
- Trim README install and runtime prose (66527db92)
- Simplify README install section (0d29554ca)
- Name the one shell tool `shell` (25089f16f)
- Document raw results for apropos groups and sandbox operations (07cf88d36)
- Make `wait` the only difference between a run and a background shell (634c0476c)
- Serve the whole session's artifacts from a metadata index (cac2e80a3)
- PLAN: name Phase 5 by its commit (4f9983d23)
- Make every run a handle: a timeout is a wait that expired (451a644a2)
- Stop forcing deferred work at namespace load, which native-image runs on the builder (8d0eae493)
- PLAN: name Phase 4 by its commit (1be019874)
- Give background shells log files and byte-offset cursors (e98cc607e)
- Paginate the displayed project list rather than the gateway's result window (a264ef547)
- Delete the project-wide rename (71f00d8c9)
- Apply :fs/access checks to struct_rename (a6557f244)
- release: update release notes for v0.1.34 (6469254b2)
- Record what a host map actually looks like in the sandbox (1afa5d007)

#### com.blockether/vis-channel-tui
- Name the one shell tool `shell` (25089f16f)
- Make `wait` the only difference between a run and a background shell (634c0476c)

#### com.blockether/vis-persistance-sqlite
- Serve the whole session's artifacts from a metadata index (cac2e80a3)

#### com.blockether/vis-provider-opencode-go
- Stop forcing deferred work at namespace load, which native-image runs on the builder (8d0eae493)



## [v0.1.34] - 2026-08-09

### Changed
- Release v0.1.34
- Exclude toolchain output from incidental attachment capture
- Stop capturing the temp file nobody named
- PLAN: record Phase 3 as done
- Replace the `ls` native tool with a sandbox `ls()` helper
- Use a deterministic provider fixture in native tests
- Companion: calculate whether Latest is needed from the current scroll position
- Verify native binaries with native tests, not only Docker builds
- Companion: show artifact notes on their tiles and keep controls legible
- Companion: one Settings dialog, this device beside the machines
- Record Phase 2 in the plan
- Replace protected paths with one :fs/access gate hook
- Companion: search is a page, and the bar keeps two marks
- Prove the native TUI, the agent entrypoint and the zai provider in the image build
- Make the container image a base a deployment extends
- Group documents by step and open them from their rows
- Pin the container agent's home to the vis user and prove it at build time
- Install a provisioning profile only where Xcode reads it
- Serve the container gateway from the native image
- Keep the transcript fixed within the keyboard-resized app layout
- Run attached-page scripts in isolation from the app origin
- Use direct operation names for sandbox attachment APIs
- Label close controls with the element they close
- Move Companion rendering styles into the relevant components
- Use the shared close control in the image viewer
- Use page text colors for close icons
- Scale image zoom by scroll distance and support Safari pinch gestures
- release: update release notes for v0.1.33

### Package changes

#### com.blockether/vis
- Release v0.1.34 (7e2d6cefa)
- Exclude toolchain output from incidental attachment capture (e8c512bae)
- Stop capturing the temp file nobody named (9386b5144)
- PLAN: record Phase 3 as done (e3240898f)
- Replace the `ls` native tool with a sandbox `ls()` helper (d3db4c514)
- Use a deterministic provider fixture in native tests (5701c9d7e)
- Companion: calculate whether Latest is needed from the current scroll position (871420423)
- Verify native binaries with native tests, not only Docker builds (72ef3fec8)
- Companion: show artifact notes on their tiles and keep controls legible (7c6fae0b9)
- Companion: one Settings dialog, this device beside the machines (df428cafe)
- Record Phase 2 in the plan (287bcda62)
- Replace protected paths with one :fs/access gate hook (49d5a182e)
- Companion: search is a page, and the bar keeps two marks (8b6bea53b)
- Prove the native TUI, the agent entrypoint and the zai provider in the image build (72bd2b6e4)
- Make the container image a base a deployment extends (2f36d3e44)
- Group documents by step and open them from their rows (c173d5421)
- Pin the container agent's home to the vis user and prove it at build time (b2656c39a)
- Install a provisioning profile only where Xcode reads it (59c889f7b)
- Serve the container gateway from the native image (b067471d4)
- Keep the transcript fixed within the keyboard-resized app layout (eb3303a52)
- Run attached-page scripts in isolation from the app origin (5c0bcda60)
- Use direct operation names for sandbox attachment APIs (3913d59c9)
- Label close controls with the element they close (b243f9cb7)
- Move Companion rendering styles into the relevant components (a4eaf0e27)
- Use the shared close control in the image viewer (00b058dd8)
- Use page text colors for close icons (80af604cf)
- Scale image zoom by scroll distance and support Safari pinch gestures (b245817ce)
- release: update release notes for v0.1.33 (9d9bf9855)

#### com.blockether/vis-channel-tui
- Use direct operation names for sandbox attachment APIs (3913d59c9)

#### com.blockether/vis-foundation-bridge
- Replace protected paths with one :fs/access gate hook (49d5a182e)

#### com.blockether/vis-persistance-sqlite
- Use direct operation names for sandbox attachment APIs (3913d59c9)



## [v0.1.33] - 2026-08-08

### Changed
- Release v0.1.33
- Put the search field and every transcript card header on one height
- Align machine-strip side borders with the page
- Page grep results with offset and next_offset
- Let a session row fill its swipe track
- Align Companion search with the app bar's trailing edge
- Default grep to 50 elements, filename fallback included
- Use the artifact image frame for sent images and a gallery for multiple images
- Stretch row-end icon buttons at pointer density as well as touch density
- Put search back on the app bar with its own magnifying glass
- Give mobile search a separate row and place Clear at the field edge
- Render MetaButton children so composer labels remain visible
- Name button variants by hierarchy and use one composer control row
- Give the companion one chip, one row, one disclosure and one remove
- Show a saved artifact revision without refetching the transcript
- Use the shared header and button in opened documents
- Remove the copy, move, delete, create_directory and file_exists tools
- Start a stroke from beside the picture, not only on its edge
- Release the companion app locally when this machine can sign
- Enforce :ext/protected-paths in the Python sandbox filesystem
- Put creation labels inside their buttons and shorten row confirmation prompts
- Show document artifacts once as cards that open an overlay viewer
- Color the Star action yellow and keep starred rows visible
- Let the app stop the turn it started again
- Exclude TestFlight builds from internal beta groups
- Give a note ten annotation threads and a comment on the whole document
- Push from workflows through one shared git-push action
- Mark annotations in theme colours and annotate plain text too
- Use a square machine switcher, highlight unread state and hide it for a single machine
- Draw a comment ordinal as a plain coloured number
- Accept any spelling of a path in vis_attach
- Clear the NEW badge on the row you just read
- Use one segmented machine switcher
- Put the session star immediately right of the title
- Number and colour markdown comments, and underline the passage each is about
- Remove the machine card below the machine switcher
- Test the Companion artifact-revision save URL against its route
- Read a note inline as source and comment on it by tapping
- Use page text colors for Add machine and increase machine-strip contrast
- Put the machine tabs and Add machine on one control height
- Give the phone a full-bleed sessions card with a fixed height
- Link every TestFlight build to every beta group
- Label the machine-strip pairing action Add machine
- Pair machines from the tab strip's plus button
- Cancel the active stroke when a pinch gesture begins
- End the machine card where its content ends
- Use one metadata text color in the session list and enclose the machine card
- Let the viewer zoom out to 50%
- Write PDF annotations with the maintained pdf-lib fork
- Support comments on notes and drawing on PDFs and images in artifact viewers
- Place machine tabs outside the machine card and remove All scope
- Give a document preview an Open chip that fills the screen
- Remove the bin/vis-agent launcher tests
- Keep a Python extension loaded between tests that ask for the same one
- Restore the transcript copy chip's own look
- Use the shared button styling for app-bar search
- Use the shared button for transcript copying and one preview container
- Open every artifact at full height
- Render markdown artifacts and let a human comment on them
- Make search the app bar and move pairing into preferences
- Make Return type a new line on phones and dismiss the keyboard on send
- Collapse vis_attach_bytes into vis_attach
- Show document artifacts plainly: no draw, hide or new tab
- Stop shelling out to real git in the tests
- Use visible button backgrounds for app-bar and machine actions
- Label Companion actions and move machine controls into the header
- Pair from the app bar and use one machine strip regardless of machine count
- Make pairing a chip and drop the tab bar
- Key shared test sandboxes to isolate suites with incompatible state
- Remove the ACP extension
- Show the machine as a chip instead of a second header
- Require UI proposals as ASCII sketches, not app-built galleries
- Remove model, reasoning, verbosity, drafts, magit palette verbs and /export-html
- Keep a renamed machine name across dev reloads
- Close the gap between a session row and its disclosure
- Cut the paramiko and sandbox-fd test walls
- Rename a machine on its own header and add a project in one tap
- Route overlay card justification through the shared run justifier
- End the phone status on the timestamp edge, with the flags against it
- Reduce unnecessary waits in the slowest gateway and loop tests
- Pin svar 0.7.109 for the 2-minute retrying TTFT watchdog
- Use plus and gear icons for the two machine-header actions
- Cap the session pager to a centred cluster
- Sit the phone row flags beside the status they qualify
- Align header names on one glyph column and always print the tally noun
- Give the first token two minutes instead of five
- Give session-row flags their own column
- Keep pagination controls in fixed positions
- Page the session list with numbered, jumpable pages
- Add a sharded parallel test runner
- Always offer the draft half and delete the Offer drafts setting
- Wall the test suite off from the public internet
- Make Manage projects the same anchored panel as the draft picker
- Frame transcript media as a plate with a docked filename label
- Move the Draft action into the project header as a split button
- Show a human-input pause only on its own session's tab
- Draw the draft mark as a forked project folder
- Add hard no-profanity rule to AGENTS.md
- Give the Draft action a folder icon
- Remove profanity from source comments and test reports
- Make the drafts setting a named choice on the shared settings cell
- Stop provider tests dialing the network and trim eval-timeout walls
- Stop the Offer drafts toggle sliding sideways
- Pad the trailing inside edge of a list row
- Stretch a row-ending icon button to its row height
- Open every dialog in the one Modal + DialogFrame
- Pin the manage-projects path bar to one fixed height
- Keep the project browser still when the pencil is taken
- Make every dialog a full-height phone sheet and one desktop box
- Refuse re-adding a folder that is already a project
- Open project browsing one level above the current project
- Dock the Manage projects footer and align its trash to the row edge
- Import UI source through Vite raw imports in the sheet test
- Make every dialog a bottom sheet on phones
- Align companion trailing controls and drop the glyph hover frame
- Keep inline images visible when a transient band opens
- Shrink compact header buttons to a 32px face with a 44px touch target
- Use the terminal background for transient panels
- Load the TUI provider dialog from one gateway call
- Enclose the transient panel and hint bar on a slightly darker background
- Render TUI diff fences compact instead of side-by-side
- Add a transient-panel border and remove tinted backgrounds and column dividers
- Pin svar 0.7.107 for uncompressed SSE streaming
- Never title a session after a pasted image's clipboard path
- Order provider limit windows shortest-first (5h before 7d)
- Keep a TUI tab's reading position across a workspace switch
- Remember where a session transcript was being read
- Never animate auto-follow scrolling in the TUI
- Drop tool name from pending-summary docstring example
- Drop unused form display exports and the dead auto-repaired flag
- Clear stale tab layouts on switch to prevent automatic scrolling
- Correct label-overrides docstring after the shell/fs tool split
- Drop same-path coalescing and the running-code-tools exception
- Apply TUI scroll position immediately after terminal resize
- Purge legacy fs/shell tool names from form and loop tests
- Split shell and filesystem tools into named operations
- Print a TUI notice's sentence without its machine code
- Unify the transient band into one embeddable component
- Use one positioning function for main-screen transient panels
- Adopt svar 0.7.106 so a declared retry cooldown is waited out
- Place the transient title on its top divider and move the palette into Tools
- Serve a live turn's text-named images from the gateway
- Position session transients above the prompt with separate backgrounds
- Report total line counts in a collapsed multi-file patch headline
- Give a form one text column by moving the focus ring out of it
- Report added/removed/modified line counts on every edit summary
- Stop blaming the provider for a turn that never reached one
- Replace unresponsive session engines instead of queueing behind them
- Give every companion list header one band
- Associate every attachment row with its turn, including tool artifacts
- Give every attachment descriptor its turn id
- Respond to cancellation even when the tab shows no active turn
- Give every header one trailing cluster and one kebab
- Share one overflow button and one header action cluster in the companion
- Unify companion overflow menus, icon buttons, and dialog closes
- Return attachment descriptors and drop the answer gallery
- Search the zipper tree with one parse instead of re-parsing per node
- Put form inputs on separate rows and remove toggle indentation
- Bump svar to 0.7.105
- Decode Python provider maps from declared field tables
- Give every C-x category its own column
- Open one blank row under every human-input label
- Lay a tall transient band out in which-key columns
- Implement C-x as a transient keyboard-command panel
- Show follow-up questions within the initiating panel
- Give every managed nREPL its own log file
- Scope the tid-less cancel to the turn its caller submitted
- Accept clean Rift drafts without pending changes
- Name the project that owns a nested skill
- Remove native tool color roles
- Revert recent folding changes
- Respect disabled Bridge toggle during commits
- Require canonical gateway client for all API calls
- Resolve nested skills from their owning projects
- Fix live session turn iteration counts
- Expose Impeccable to repository sessions
- Keep skill slash commands root-only
- Make nested slash commands project-relative
- Fix wait card command rendering
- Clear unread badge after live answer settles
- Simplify session list borders
- Remove retry_native replay verb
- Auto-connect companion dev gateways
- Compact project rows around new session
- Center compact new session buttons
- Keep new session button compact
- Canonicalize workspace roots at persistence
- Show companion diffs in one unified column
- Keep project roots canonical
- Put project borders on the clickable header
- Fix HTTP migration namespace compilation
- Give every project header both borders
- Use babashka HTTP client and preserve requested services
- Extract Web Push protocol interop helpers
- Refactor gateway Web Push interop
- Render filesystem copy results as expandable cards
- Fix sticky machine border seams
- Keep Magit responsive during commit verification
- Keep browser push gateway-local
- Keep machine banner borders single
- Finish pending companion and engine work

### Package changes

#### com.blockether/vis
- Release v0.1.33 (2ebb36887)
- Put the search field and every transcript card header on one height (f8df6596e)
- Align machine-strip side borders with the page (f17a0baa9)
- Page grep results with offset and next_offset (be31c6165)
- Let a session row fill its swipe track (94f996d60)
- Align Companion search with the app bar's trailing edge (3102648f0)
- Default grep to 50 elements, filename fallback included (d6b9d2253)
- Use the artifact image frame for sent images and a gallery for multiple images (116c59834)
- Stretch row-end icon buttons at pointer density as well as touch density (c85b77e9a)
- Put search back on the app bar with its own magnifying glass (ba9296498)
- Give mobile search a separate row and place Clear at the field edge (85d9d3b4c)
- Render MetaButton children so composer labels remain visible (3bae6b37d)
- Name button variants by hierarchy and use one composer control row (bb59694f1)
- Give the companion one chip, one row, one disclosure and one remove (0d3274b0b)
- Show a saved artifact revision without refetching the transcript (94b26fdc5)
- Use the shared header and button in opened documents (b430dea50)
- Remove the copy, move, delete, create_directory and file_exists tools (87c1562ea)
- Start a stroke from beside the picture, not only on its edge (686ea2827)
- Release the companion app locally when this machine can sign (7ad4c1123)
- Enforce :ext/protected-paths in the Python sandbox filesystem (b11aa1706)
- Put creation labels inside their buttons and shorten row confirmation prompts (2d4b8e7ec)
- Show document artifacts once as cards that open an overlay viewer (65cf41550)
- Color the Star action yellow and keep starred rows visible (8ead5cd33)
- Let the app stop the turn it started again (421734b0e)
- Exclude TestFlight builds from internal beta groups (6cef66c7c)
- Give a note ten annotation threads and a comment on the whole document (8b832e827)
- Push from workflows through one shared git-push action (5f4e33ac9)
- Mark annotations in theme colours and annotate plain text too (7c3ba0413)
- Use a square machine switcher, highlight unread state and hide it for a single machine (305cd6789)
- Draw a comment ordinal as a plain coloured number (53d371558)
- Accept any spelling of a path in vis_attach (d383fed53)
- Clear the NEW badge on the row you just read (aea33924a)
- Use one segmented machine switcher (050cb9b70)
- Put the session star immediately right of the title (c8b6263e2)
- Number and colour markdown comments, and underline the passage each is about (1167b97b4)
- Remove the machine card below the machine switcher (7d1bfb53f)
- Test the Companion artifact-revision save URL against its route (637600b9b)
- Read a note inline as source and comment on it by tapping (1a706229c)
- Use page text colors for Add machine and increase machine-strip contrast (e0918c09d)
- Put the machine tabs and Add machine on one control height (02700e1ed)
- Give the phone a full-bleed sessions card with a fixed height (8e771c3e9)
- Link every TestFlight build to every beta group (9142379af)
- Label the machine-strip pairing action Add machine (41715e01e)
- Pair machines from the tab strip's plus button (ec71c1c2a)
- Cancel the active stroke when a pinch gesture begins (ebcc90c27)
- End the machine card where its content ends (e41345a66)
- Use one metadata text color in the session list and enclose the machine card (2e312c16f)
- Let the viewer zoom out to 50% (f93e02b32)
- Write PDF annotations with the maintained pdf-lib fork (1a0d386d5)
- Support comments on notes and drawing on PDFs and images in artifact viewers (7fde3d069)
- Place machine tabs outside the machine card and remove All scope (eec70eb58)
- Give a document preview an Open chip that fills the screen (76164492e)
- Remove the bin/vis-agent launcher tests (b3f98438a)
- Keep a Python extension loaded between tests that ask for the same one (efb5d97d2)
- Restore the transcript copy chip's own look (82383147c)
- Use the shared button styling for app-bar search (3ed7d5270)
- Use the shared button for transcript copying and one preview container (6586e491d)
- Open every artifact at full height (a4e500782)
- Render markdown artifacts and let a human comment on them (c4a1ea54f)
- Make search the app bar and move pairing into preferences (7308e9c00)
- Make Return type a new line on phones and dismiss the keyboard on send (da74a5be7)
- Collapse vis_attach_bytes into vis_attach (1afa4df70)
- Show document artifacts plainly: no draw, hide or new tab (774cfb6a8)
- Stop shelling out to real git in the tests (e0d8aa5ca)
- Use visible button backgrounds for app-bar and machine actions (b498ea4e9)
- Label Companion actions and move machine controls into the header (cc7f57260)
- Pair from the app bar and use one machine strip regardless of machine count (50cadeda4)
- Make pairing a chip and drop the tab bar (975a0d4b7)
- Key shared test sandboxes to isolate suites with incompatible state (545cad9e5)
- Remove the ACP extension (8e6e9e413)
- Show the machine as a chip instead of a second header (6e9e6ef28)
- Require UI proposals as ASCII sketches, not app-built galleries (afac2f6ae)
- Remove model, reasoning, verbosity, drafts, magit palette verbs and /export-html (0d255f454)
- Keep a renamed machine name across dev reloads (13aafb0b7)
- Close the gap between a session row and its disclosure (bb611b512)
- Cut the paramiko and sandbox-fd test walls (682e4206e)
- Rename a machine on its own header and add a project in one tap (3295bc072)
- End the phone status on the timestamp edge, with the flags against it (0687d2486)
- Reduce unnecessary waits in the slowest gateway and loop tests (375fce532)
- Pin svar 0.7.109 for the 2-minute retrying TTFT watchdog (4de9b8291)
- Use plus and gear icons for the two machine-header actions (e1b46d338)
- Cap the session pager to a centred cluster (cbeb3e224)
- Sit the phone row flags beside the status they qualify (52012ca27)
- Align header names on one glyph column and always print the tally noun (f3f29d16a)
- Give the first token two minutes instead of five (75fae850f)
- Give session-row flags their own column (620af0f38)
- Keep pagination controls in fixed positions (0b92b77b3)
- Page the session list with numbered, jumpable pages (6db2a1982)
- Add a sharded parallel test runner (293ea7e19)
- Always offer the draft half and delete the Offer drafts setting (0561f5fd6)
- Wall the test suite off from the public internet (1275bf716)
- Make Manage projects the same anchored panel as the draft picker (3f617032b)
- Frame transcript media as a plate with a docked filename label (1bfa6855e)
- Move the Draft action into the project header as a split button (07ed1075f)
- Draw the draft mark as a forked project folder (030af03e3)
- Add hard no-profanity rule to AGENTS.md (d0045b87f)
- Give the Draft action a folder icon (13529ded0)
- Remove profanity from source comments and test reports (d56c65216)
- Make the drafts setting a named choice on the shared settings cell (c0d100981)
- Stop provider tests dialing the network and trim eval-timeout walls (5326ced75)
- Stop the Offer drafts toggle sliding sideways (c844743eb)
- Pad the trailing inside edge of a list row (520e11f29)
- Stretch a row-ending icon button to its row height (98a999030)
- Open every dialog in the one Modal + DialogFrame (ae7c9a2c6)
- Pin the manage-projects path bar to one fixed height (309299e32)
- Keep the project browser still when the pencil is taken (e222d043e)
- Make every dialog a full-height phone sheet and one desktop box (479d482a7)
- Refuse re-adding a folder that is already a project (c0eacae97)
- Open project browsing one level above the current project (353b0ac01)
- Dock the Manage projects footer and align its trash to the row edge (80d33e9ad)
- Import UI source through Vite raw imports in the sheet test (1e2bd6cda)
- Make every dialog a bottom sheet on phones (27606096f)
- Align companion trailing controls and drop the glyph hover frame (e9d60a060)
- Shrink compact header buttons to a 32px face with a 44px touch target (3b0fdbaf1)
- Load the TUI provider dialog from one gateway call (c181c0896)
- Pin svar 0.7.107 for uncompressed SSE streaming (2c114ac36)
- Never title a session after a pasted image's clipboard path (3ccc7ea62)
- Order provider limit windows shortest-first (5h before 7d) (e50e51b0b)
- Remember where a session transcript was being read (949000137)
- Drop tool name from pending-summary docstring example (75e3858ef)
- Drop unused form display exports and the dead auto-repaired flag (75bfd91ba)
- Correct label-overrides docstring after the shell/fs tool split (020ed396f)
- Drop same-path coalescing and the running-code-tools exception (6611bbb1b)
- Purge legacy fs/shell tool names from form and loop tests (3e16113bf)
- Split shell and filesystem tools into named operations (5846c9dc9)
- Adopt svar 0.7.106 so a declared retry cooldown is waited out (492c93ff8)
- Serve a live turn's text-named images from the gateway (31970dec1)
- Report total line counts in a collapsed multi-file patch headline (a357ce607)
- Report added/removed/modified line counts on every edit summary (1fb5fe24f)
- Stop blaming the provider for a turn that never reached one (0b8194c57)
- Replace unresponsive session engines instead of queueing behind them (3e813c15a)
- Give every companion list header one band (bc5516194)
- Give every attachment descriptor its turn id (eec04cf37)
- Give every header one trailing cluster and one kebab (2661521fc)
- Share one overflow button and one header action cluster in the companion (795346602)
- Unify companion overflow menus, icon buttons, and dialog closes (c4963e1d2)
- Return attachment descriptors and drop the answer gallery (2d29bf3e9)
- Search the zipper tree with one parse instead of re-parsing per node (54e508e2c)
- Bump svar to 0.7.105 (f0e35f757)
- Decode Python provider maps from declared field tables (7ae92e716)
- Scope the tid-less cancel to the turn its caller submitted (9daf44093)
- Accept clean Rift drafts without pending changes (8de1c5504)
- Name the project that owns a nested skill (5d399ef38)
- Remove native tool color roles (3f92b2cbd)
- Revert recent folding changes (57f722736)
- Require canonical gateway client for all API calls (645235f83)
- Resolve nested skills from their owning projects (df1592e7d)
- Fix live session turn iteration counts (e99f19e8e)
- Expose Impeccable to repository sessions (6dba3f4ba)
- Keep skill slash commands root-only (d1809bdb6)
- Make nested slash commands project-relative (2385a429f)
- Fix wait card command rendering (26e96a2e4)
- Clear unread badge after live answer settles (886e10997)
- Simplify session list borders (06dd224e1)
- Remove retry_native replay verb (81097fbdc)
- Auto-connect companion dev gateways (4d6e6a1a2)
- Compact project rows around new session (3028852d4)
- Center compact new session buttons (51cbff21b)
- Keep new session button compact (2213321b3)
- Canonicalize workspace roots at persistence (e181774b8)
- Show companion diffs in one unified column (a79d29b58)
- Keep project roots canonical (4317177dc)
- Put project borders on the clickable header (455d4135f)
- Fix HTTP migration namespace compilation (ce754530a)
- Give every project header both borders (faaa463bc)
- Use babashka HTTP client and preserve requested services (a4dc97066)
- Extract Web Push protocol interop helpers (e22d2ae18)
- Refactor gateway Web Push interop (5983d042a)
- Render filesystem copy results as expandable cards (c8367cb76)
- Fix sticky machine border seams (2ec8f9a96)
- Keep browser push gateway-local (4dedb0cc5)
- Keep machine banner borders single (3a0377cdd)
- Finish pending companion and engine work (ab1db24db)

#### com.blockether/vis-channel-tui
- Remove model, reasoning, verbosity, drafts, magit palette verbs and /export-html (0d255f454)
- Route overlay card justification through the shared run justifier (86adb7aaa)
- Wall the test suite off from the public internet (1275bf716)
- Show a human-input pause only on its own session's tab (e1ff3aa14)
- Remove profanity from source comments and test reports (d56c65216)
- Keep inline images visible when a transient band opens (2ab21ff16)
- Use the terminal background for transient panels (f670c026d)
- Load the TUI provider dialog from one gateway call (c181c0896)
- Enclose the transient panel and hint bar on a slightly darker background (d639c94cd)
- Render TUI diff fences compact instead of side-by-side (cf36e81c8)
- Add a transient-panel border and remove tinted backgrounds and column dividers (12f68cc6d)
- Order provider limit windows shortest-first (5h before 7d) (e50e51b0b)
- Keep a TUI tab's reading position across a workspace switch (c896ed12d)
- Never animate auto-follow scrolling in the TUI (6b2a8111e)
- Clear stale tab layouts on switch to prevent automatic scrolling (8d2b238ce)
- Drop same-path coalescing and the running-code-tools exception (6611bbb1b)
- Apply TUI scroll position immediately after terminal resize (c6dd2fe6f)
- Print a TUI notice's sentence without its machine code (e7146ae58)
- Unify the transient band into one embeddable component (3fc733b99)
- Use one positioning function for main-screen transient panels (2ff6b8f0d)
- Place the transient title on its top divider and move the palette into Tools (4be2df9f7)
- Position session transients above the prompt with separate backgrounds (b9a9db2d2)
- Give a form one text column by moving the focus ring out of it (699faae0d)
- Respond to cancellation even when the tab shows no active turn (8e5f97569)
- Return attachment descriptors and drop the answer gallery (2d29bf3e9)
- Put form inputs on separate rows and remove toggle indentation (bfd1c544e)
- Decode Python provider maps from declared field tables (7ae92e716)
- Give every C-x category its own column (151340f56)
- Open one blank row under every human-input label (9bc3de016)
- Lay a tall transient band out in which-key columns (1d67bfabb)
- Implement C-x as a transient keyboard-command panel (f20d4c7aa)
- Show follow-up questions within the initiating panel (5414f777b)
- Scope the tid-less cancel to the turn its caller submitted (9daf44093)
- Remove native tool color roles (3f92b2cbd)
- Keep Magit responsive during commit verification (d0531b830)
- Finish pending companion and engine work (ab1db24db)

#### com.blockether/vis-foundation-bridge
- Respect disabled Bridge toggle during commits (e2907fb8d)
- Finish pending companion and engine work (ab1db24db)

#### com.blockether/vis-foundation-search
- Remove native tool color roles (3f92b2cbd)
- Finish pending companion and engine work (ab1db24db)

#### com.blockether/vis-foundation-voice
- Fix HTTP migration namespace compilation (ce754530a)
- Use babashka HTTP client and preserve requested services (a4dc97066)
- Finish pending companion and engine work (ab1db24db)

#### com.blockether/vis-language-clojure
- Give every managed nREPL its own log file (f0c3c358a)
- Finish pending companion and engine work (ab1db24db)

#### com.blockether/vis-language-python
- Finish pending companion and engine work (ab1db24db)

#### com.blockether/vis-language-typescript-bun
- Finish pending companion and engine work (ab1db24db)

#### com.blockether/vis-persistance-sqlite
- Render markdown artifacts and let a human comment on them (c4a1ea54f)
- Collapse vis_attach_bytes into vis_attach (1afa4df70)
- Reduce unnecessary waits in the slowest gateway and loop tests (375fce532)
- Associate every attachment row with its turn, including tool artifacts (ab7a722da)
- Finish pending companion and engine work (ab1db24db)

#### com.blockether/vis-provider-anthropic
- Finish pending companion and engine work (ab1db24db)

#### com.blockether/vis-provider-github-copilot
- Finish pending companion and engine work (ab1db24db)

#### com.blockether/vis-provider-openai-codex
- Finish pending companion and engine work (ab1db24db)

#### com.blockether/vis-provider-opencode-go
- Finish pending companion and engine work (ab1db24db)

#### com.blockether/vis-provider-openrouter
- Finish pending companion and engine work (ab1db24db)

#### com.blockether/vis-provider-standard
- Finish pending companion and engine work (ab1db24db)

#### com.blockether/vis-provider-zai
- Finish pending companion and engine work (ab1db24db)



## [v0.1.32] - 2026-08-06

### Changed
- Release v0.1.32
- Drop stale workspace backend re-exports from core
- Allow per-model provider API styles
- Match machine-list header typography
- Improve machine-list headers and attachment controls
- Use the shared Button component for doc-artifact toolbar controls
- companion: let a pinch start while a stroke is in progress
- Combine the artifact sheet title and filter rows
- Drop oversized py-2 override from image-viewer/annotation buttons
- Raise ArtifactsSheet z-index above transcript copy buttons
- Bridge extension: throw on missing :workspace/root instead of falling back to user.dir
- companion: resume last session on cold hashless relaunch
- Drop bossy "ATTACH ONE OR TWO PER TURN" framing from attach shim's prompt-facing description
- Print every shim's supported surface in the system prompt
- Write every shim description as an editable multi-line str
- Keep document updates under one name
- Version artifacts under a shared name
- Hardcode workspace backend to Rift, remove pluggable backend registry
- Right-align machine overflow menus and match project-header typography
- Add vis-agent gateway mcp CLI commands
- Replace ⋯ glyph with a proper DotsIcon in the icon set
- Remove the machine-list overflow menu; retain one per machine header
- Rename release-companion skill to release-companion-hotfix
- Remove the /clear slash command
- Fix iOS keyboard glitch when tapping a slash command
- Group machine actions in one overflow menu and allow session project selection
- Suspend the zoom-viewer snap transition during a live pinch/pan
- Fit the composer text to its own line box
- Increase small-text sizing intervals and remove fixed line height
- release: update release notes for v0.1.31
- Draw the design board with the app's own list components

### Package changes

#### com.blockether/vis
- Release v0.1.32 (6d4bf9101)
- Drop stale workspace backend re-exports from core (5609ac9f2)
- Allow per-model provider API styles (efb7b129d)
- Match machine-list header typography (1cf300753)
- Improve machine-list headers and attachment controls (93d4aff0b)
- Use the shared Button component for doc-artifact toolbar controls (c17473390)
- companion: let a pinch start while a stroke is in progress (5ed890df4)
- Combine the artifact sheet title and filter rows (48fde2874)
- Drop oversized py-2 override from image-viewer/annotation buttons (9b344dc58)
- Raise ArtifactsSheet z-index above transcript copy buttons (9abaf9a00)
- companion: resume last session on cold hashless relaunch (ee72aad57)
- Drop bossy "ATTACH ONE OR TWO PER TURN" framing from attach shim's prompt-facing description (344923028)
- Print every shim's supported surface in the system prompt (da99aadd0)
- Write every shim description as an editable multi-line str (64fcd44c1)
- Keep document updates under one name (06424ae2f)
- Version artifacts under a shared name (4e5ba78ab)
- Hardcode workspace backend to Rift, remove pluggable backend registry (a84314623)
- Right-align machine overflow menus and match project-header typography (c269eefa3)
- Add vis-agent gateway mcp CLI commands (74f26e03c)
- Replace ⋯ glyph with a proper DotsIcon in the icon set (52280c55e)
- Remove the machine-list overflow menu; retain one per machine header (32f70e99b)
- Rename release-companion skill to release-companion-hotfix (386459ad6)
- Remove the /clear slash command (398d28da8)
- Fix iOS keyboard glitch when tapping a slash command (23cbf2f1b)
- Group machine actions in one overflow menu and allow session project selection (62daee7ea)
- Suspend the zoom-viewer snap transition during a live pinch/pan (577388d1f)
- Fit the composer text to its own line box (c877137e0)
- Increase small-text sizing intervals and remove fixed line height (5f45e7f0b)
- release: update release notes for v0.1.31 (507ca8dc1)
- Draw the design board with the app's own list components (0f423eb9b)

#### com.blockether/vis-foundation-bridge
- Bridge extension: throw on missing :workspace/root instead of falling back to user.dir (cb4e63b8e)

#### com.blockether/vis-persistance-sqlite
- Version artifacts under a shared name (4e5ba78ab)



## [v0.1.31] - 2026-08-05

### Changed
- Release v0.1.31
- Prove format_code/lint_code's invoke-symbol-wrapper respects draft cwd
- Prove native-handler workspace-root fix covers repl/repl_connect/repl_eval
- Accept fold-record anchor syntax in session_fold
- Use app controls and layout in the design proposal
- Bind workspace context for native handler-tool dispatch
- Add opencode-go provider with per-model wire routing
- Render the path edit pencil without a button background
- Photograph the chosen session flow: machine menu, path pencil, one switch
- Refuse an unparseable session_fold scope id instead of acking a fold of nothing
- Show per-file +/- line counts in the /draft apply report
- Keep an icon's size when a caller only styles it
- Fix non-deterministic model picker title in the add-provider band
- Show draft workspace name in session header status row
- Check home for dotfiles where the filesystem root has none
- Refresh the audit snapshot for imaging 0.1.9
- Refuse a misplaced shell options map by name
- Spec the TUI transient and compute its layout once
- Compose transient panels through embed-transient!
- Revert "Rename bar identifiers to baz"
- feat(tui): answer every /draft slash with the draft band
- fix(gateway,hitl): one sid spelling in the registry, lock-free hydrate, OTP as a secret
- Serve ls of an unindexable directory from fff itself
- Split the draft band into create, switch and abandon commands
- Merge the draft transient's Create and Danger groups into Actions
- Implement draft controls as a Magit transient panel
- Make environment refresh! a host-only /reload hook
- Make environment refresh host-only, off the Python sandbox
- Convey caller thread bindings into the structural scan pool
- Enforce the provider auth cooldown vis already logged
- Fall back to a filesystem walk when ls cannot use fff
- Track agent skills under .agents/
- Rename bar identifiers to baz
- Remove /draft blank
- Replay every parked human-input request on attach
- Surface daemon-side human input in the terminal
- Run bang turns in the session workspace root
- Separate the artifact section from the dark controls above it
- Find search hits the session list has not paged in, and date the rows
- Draw every companion icon at one optical size
- Stream empty-reply resends live and name why each provider call exists
- Pretty-print nested status_fn maps in provider status text
- Draw every control mark in the companion as a real icon
- Size the artifacts chip to the session id beside it and give it a paperclip
- Make the favorite star icon truly yellow
- Keep the caller's session inside a bounded provider probe
- Make failed-turn error cards selectable in the TUI transcript
- Match the artifact-sheet header to dialog-header height
- Keep Python provider limits rows valid
- Open text artifacts and give the artifacts sheet canonical chrome
- Name the provider and model a stalled turn died on
- Bound provider probes off the UI thread
- Pin the strings-only Python boundary across the whole tool surface
- Refuse human input requests without a session
- Cross the Python boundary string-clean from every environment symbol
- Cache companion artifacts on the device and page a gallery by size
- List attachments without their bytes and filter history like the byte endpoint
- Move the desktop header tabs to the right, beside the cog
- Split extension jail policy modes
- Automate iOS crash collection
- Anchor the desktop header tabs to the left edge
- Serve attachment bytes from the list the descriptors number
- Treat a blank rg include glob as no filter
- Release iOS keyboard before backgrounding
- Add one artifact index for all session output
- Keep trusted extension shell outside the jail
- Guard collapsed tool result memory
- Unify filesystem tool input schema
- Allow trusted extensions to spawn subprocesses
- Extract the annotation stack into reusable single-purpose modules
- Give the TUI error card a margin row and bottom padding
- Make the artifacts gallery proposals operable and touch-sized
- Paint a failed turn as a card in the TUI
- Stop advertising strict tools on every wire
- Log the tool-call transport wreckage the door drops
- Advertise :strict only when supported by the request API format
- Refuse a tool-call arguments payload that is not an object
- Decode drifted escapes in one linear allocation-free pass
- Propose three Artifacts gallery designs for the session header
- Drop leaked tool-call close tags from tool arguments
- Describe a failed turn in its own terminal event
- Decode drifted \uXXXX escapes only into visible assigned characters
- Let the app annotate a PDF page or an HTML artifact and attach it
- fix(gateway/bus): mirror sibling events under the sid the process registered
- Decode drifted unicode escapes in patch and struct_patch text
- Name the voice job SSE stream so clients cannot confuse it with the session log
- Cross-validate every anydoc example against the engine

### Package changes

#### com.blockether/vis
- Release v0.1.31 (91f6db754)
- Prove format_code/lint_code's invoke-symbol-wrapper respects draft cwd (80a31e269)
- Prove native-handler workspace-root fix covers repl/repl_connect/repl_eval (3c7620aec)
- Accept fold-record anchor syntax in session_fold (52d4e4c3a)
- Use app controls and layout in the design proposal (d3187b86a)
- Bind workspace context for native handler-tool dispatch (6afd4bf25)
- Add opencode-go provider with per-model wire routing (a6dc50277)
- Render the path edit pencil without a button background (9a13e8a00)
- Photograph the chosen session flow: machine menu, path pencil, one switch (3c94a6df4)
- Refuse an unparseable session_fold scope id instead of acking a fold of nothing (6cc908129)
- Show per-file +/- line counts in the /draft apply report (3695a2a1b)
- Keep an icon's size when a caller only styles it (a16f467c8)
- Show draft workspace name in session header status row (d1eaf593d)
- Check home for dotfiles where the filesystem root has none (0be3bca04)
- Refresh the audit snapshot for imaging 0.1.9 (80df2e0ea)
- Refuse a misplaced shell options map by name (92e01d772)
- Revert "Rename bar identifiers to baz" (8105572f7)
- fix(gateway,hitl): one sid spelling in the registry, lock-free hydrate, OTP as a secret (fd152579d)
- Serve ls of an unindexable directory from fff itself (23d49aaa7)
- Make environment refresh! a host-only /reload hook (c2cc94560)
- Make environment refresh host-only, off the Python sandbox (cea42698a)
- Convey caller thread bindings into the structural scan pool (e0459543e)
- Enforce the provider auth cooldown vis already logged (b1c1c50bc)
- Fall back to a filesystem walk when ls cannot use fff (16b25bccd)
- Track agent skills under .agents/ (6ace873ab)
- Rename bar identifiers to baz (d921da75a)
- Remove /draft blank (45f5ff1fa)
- Surface daemon-side human input in the terminal (537da3648)
- Run bang turns in the session workspace root (4b4989131)
- Separate the artifact section from the dark controls above it (14a251b7f)
- Find search hits the session list has not paged in, and date the rows (f79fba147)
- Draw every companion icon at one optical size (770e51cda)
- Stream empty-reply resends live and name why each provider call exists (8569d0fed)
- Pretty-print nested status_fn maps in provider status text (27beac717)
- Draw every control mark in the companion as a real icon (5345456ec)
- Size the artifacts chip to the session id beside it and give it a paperclip (01d4a9eac)
- Make the favorite star icon truly yellow (674b790cd)
- Keep the caller's session inside a bounded provider probe (1e08f32a1)
- Match the artifact-sheet header to dialog-header height (702eb438d)
- Keep Python provider limits rows valid (92a9400b6)
- Open text artifacts and give the artifacts sheet canonical chrome (51005c0ed)
- Name the provider and model a stalled turn died on (c4482e973)
- Bound provider probes off the UI thread (5e863831a)
- Pin the strings-only Python boundary across the whole tool surface (da43f3352)
- Refuse human input requests without a session (9eb733c90)
- Cross the Python boundary string-clean from every environment symbol (2ab1690ec)
- Cache companion artifacts on the device and page a gallery by size (4ab23fa96)
- List attachments without their bytes and filter history like the byte endpoint (f1d3de024)
- Move the desktop header tabs to the right, beside the cog (c659e46f5)
- Split extension jail policy modes (27a7da8a3)
- Automate iOS crash collection (25fd7f414)
- Anchor the desktop header tabs to the left edge (edb5c0606)
- Serve attachment bytes from the list the descriptors number (e64b35427)
- Treat a blank rg include glob as no filter (bb617c375)
- Release iOS keyboard before backgrounding (376ca3b23)
- Add one artifact index for all session output (d62ac00b4)
- Keep trusted extension shell outside the jail (a6aecf9f9)
- Guard collapsed tool result memory (38f630b98)
- Unify filesystem tool input schema (f62d39a97)
- Allow trusted extensions to spawn subprocesses (cf6498c3a)
- Extract the annotation stack into reusable single-purpose modules (d88225c54)
- Make the artifacts gallery proposals operable and touch-sized (66166db20)
- Stop advertising strict tools on every wire (6d60bf87f)
- Log the tool-call transport wreckage the door drops (b6a5630e0)
- Advertise :strict only when supported by the request API format (0276623e9)
- Refuse a tool-call arguments payload that is not an object (242250462)
- Decode drifted escapes in one linear allocation-free pass (34fdf9f66)
- Propose three Artifacts gallery designs for the session header (44aac9a23)
- Drop leaked tool-call close tags from tool arguments (a7fd20b95)
- Describe a failed turn in its own terminal event (5dc4e2abf)
- Decode drifted \uXXXX escapes only into visible assigned characters (3bfb8633d)
- Let the app annotate a PDF page or an HTML artifact and attach it (66f6d90ba)
- fix(gateway/bus): mirror sibling events under the sid the process registered (64d0e8de7)
- Decode drifted unicode escapes in patch and struct_patch text (90b79ba69)
- Name the voice job SSE stream so clients cannot confuse it with the session log (6237baaa9)
- Cross-validate every anydoc example against the engine (380d8f0ae)

#### com.blockether/vis-channel-tui
- Fix non-deterministic model picker title in the add-provider band (996e8422e)
- Spec the TUI transient and compute its layout once (a1235b3a3)
- Compose transient panels through embed-transient! (aa009dad5)
- Revert "Rename bar identifiers to baz" (8105572f7)
- feat(tui): answer every /draft slash with the draft band (4dcfef4e7)
- fix(gateway,hitl): one sid spelling in the registry, lock-free hydrate, OTP as a secret (fd152579d)
- Split the draft band into create, switch and abandon commands (35adceb1e)
- Merge the draft transient's Create and Danger groups into Actions (2f39dafc8)
- Implement draft controls as a Magit transient panel (d1cef6941)
- Rename bar identifiers to baz (d921da75a)
- Remove /draft blank (45f5ff1fa)
- Replay every parked human-input request on attach (03e86ba9c)
- Surface daemon-side human input in the terminal (537da3648)
- Stream empty-reply resends live and name why each provider call exists (8569d0fed)
- Make failed-turn error cards selectable in the TUI transcript (1f9ab4fcf)
- Bound provider probes off the UI thread (5e863831a)
- Give the TUI error card a margin row and bottom padding (3a8364543)
- Paint a failed turn as a card in the TUI (a18825579)

#### com.blockether/vis-persistance-sqlite
- List attachments without their bytes and filter history like the byte endpoint (f1d3de024)

#### com.blockether/vis-provider-opencode-go
- Add opencode-go provider with per-model wire routing (a6dc50277)



## [v0.1.28] - 2026-08-04

### Changed
- Release v0.1.28
- Serve the installer and the vis-agent command as release assets
- Crown the start menu with the Blockether yellow
- Keep the start menu reading parked drafts when the menu is re-anchored
- Add a dark-theme Vis logo and remove background color from transparent assets
- Fix numpy and PIL sandbox shim gaps for image work
- Take the keyboard down before the attachment sheet
- Delete a session without waiting on its live teardown
- Point the design-shots section at cap/shot!
- Make TUI screenshots one call and paint italic and underline like a terminal
- Build the OAuth file refresher lazily so its lock path is the user's
- Re-anchor the start menu on resize instead of closing it
- Align disclosure copy targets with their rendered content
- Photograph where the Blockether yellow goes on the start menu
- Read the environment at runtime, not at native-image build time
- Give each machine a distinct colored indicator in the session list
- Give every commit on main its own CI run
- Rasterize a bold run as bold, not as the mono face's only weight
- Never cancel a CI run for the commit already on main
- Select the runtime an update names
- Use inverse text colors for vis-table card headers
- Clone the dev checkout on main when there is none
- Separate machines in the sessions list with air and a banner
- Keep the vis-table card's row bands inside the frame
- Dress the vis-table card as a sheet: muted rules, banded head, zebra rows
- Prove the canvas flush beats reflection, not a stopwatch
- Float sessions holding unsent work and keep their attachments
- Offer none authentication in the paramiko shim SSH server
- Make the urllib3 shim a package, not one flat module
- Use a green background rather than green text for the live badge
- Rasterize captured TUI frames in Clojure, in the theme's own colours
- Report the inspected session's turn and form-level failures
- Ignore Wrangler local dev state
- Give the live count the unread badge's filled block, in green
- Refresh the companion incremental build info
- Record svar 0.7.100 in the dependency audit
- Judge the PIL pixel-read budget by canvas ratio, not wall clock
- Report the real cause when a lazy Python shim fails to import
- Render a vis-table preview as one stretched card
- Pin ruff at 0.3.4, whose reported version is the released one
- Cross-validate the vis-table pipeline on the TUI
- Limit turns with no provider output using a first-output timeout
- Stop cancel from settling a live turn's durable row
- Keep attached CSV rows out of model context and rebuild the grid
- Fail a Python lint/format target that holds no Python
- Bracket the live count in a scope chip
- Name the publisher's relay by default on the gateway too
- Show live and unread machine counts in the scope strip
- Let a device name the relay that sealed its grant
- Add ruled-grid and cell-inspector table design proposals
- Reformat the bs4 shim with ruff
- Count the files a Python lint read, not the ones with findings
- Show unread as the filled badge, not a bare number
- Report rows changed from sqlite3 executemany
- Make the urllib3 shim match urllib3 2.x behaviour
- Render tables through a vendored python-tabulate
- Page the CSV table viewer instead of filtering it
- Show a chip's live count as a coloured (N)
- Drop unresolvable fault locations from Clojure test results
- Keep an Android device Google only disliked one message from
- Decide a notification's size before a provider does
- Add a vis-table design gallery variant
- Show the selected relay and explain relay rejection
- Make the requests and httpx shims behave like the real clients
- Retry transient relay failures once and require HTTPS for delivery grants
- Fetch the relay healthcheck URL the workflow was given
- Register through the relay when a machine holds no push key
- Expose httpx.Response.elapsed in the sandbox shim
- Calculate strict-tool cost from provider grammar capacity
- Render attached CSV as an interactive table in TUI and companion
- Grant the relay workflow only what a deploy needs
- Bound the relay's request body and never leak a stack trace
- Stream iterable request bodies instead of form-encoding them
- Correct the APNs environment-retry comment for a stateless relay
- Seal the relay's grants and delete its database
- Meter the relay's public routes before they can cost anything
- Deploy the relay from CI on every commit that touches it
- Relay push through a grant so a gateway needs no signing key
- Size the fleet scope chips to the app control scale
- Keep sessions with unsent messages in the companion list as dirty rows
- Accept a label caption on vis_attach and vis_attach_bytes
- Constrain sampling of the tools whose payload can be mis-serialized
- Document red-then-green regression discipline and link regression tests to their issues
- Document that APNs and FCM credentials bind to the app build
- Identify Companion search as spanning machines
- Make struct_patch `match` a sub-expression selector under every locator
- Organize companion sessions by machine
- Keep a timed-out Python block's output and budget HTTP evals
- Derive per-tool strict sampling from the wire schema
- Add companion design gallery for screenshotted UI proposals
- Keep enforceable schema constraints on the model-facing wire
- Detect awaitables by type so BeautifulSoup survives auto-settle
- Name the sending gateway in every push alert
- Accept a scheme-less gateway address in the connect form
- Paint authored line breaks in the companion thinking card
- Correct the tool-schema docstring: nothing re-validates inbound input
- Run the container gateway on the JVM instead of the native binary
- Keep a shell command's own line structure in the COMMAND card
- Coerce a stringified patch edits batch instead of refusing it
- Keep tool-authored blank lines inside op-card sections
- Enforce queue retraction at the single queued-turn writer
- Run settings MCP and provider verbs as magit transients
- Render a pending git call with the finished card's renderers
- Coerce reversed and non-positive cat windows instead of failing the read
- Make the TUI queue mirror survive repeats, cancels and acks
- Pin the Character/codePointAt registration every YAML read needs
- Render a running native call with the finished card's own renderer
- Name the offending cat range window in the rejection message
- Correct the queue-mirror identity docstring for optimistic rows
- Show a queued TUI submission the instant it is sent
- Extract the magit transient into an embeddable component
- Key the live render cache on a running call's display fields
- Render a running native call as its own op-card
- Guard TUI submissions in flight against double queueing
- Move providers into TUI Settings
- Carry native input on every pending tool-call block
- Pin svar 0.7.99 so provider responses are never interned
- Default TUI frame renders to the bundled JetBrains Mono
- Pass the requested font family through the PIL shim bridge
- Probe GraalPy context health instead of matching exception text
- Cap rendered TUI frame PNGs at 1024px per side
- Heal Python extension symbols whose context was torn down
- Pin svar 0.7.98 so tool arguments are never interned
- Narrow the tool-call door to model drift and extension EDN
- Bind the session environment for Python hook callbacks
- Record the measured cost of dropping builder swap and heap limits
- Measure the wire image cap on the base64 payload
- Render TUI capture frames legibly and under a 2000px cap
- Stamp every Python sandbox shim with __file__ and __version__
- Pin svar 0.7.97 for strings-only tool arguments
- Drop launcher-owned runtime and update commands from the binary
- Measure every outgoing image against the pixel limit
- Normalize svar tool calls to strings at one engine door
- Limit outgoing image dimensions for multi-image requests
- Pin the owned source checkout instead of cloning it
- Cross the PIL draw bridge once per run and convert rasters without reflection
- Align the Magit transient panel with the dialog's bottom controls
- Test that notification taps open the associated session
- Batch PIL draw ops into one cdylib call
- Open the session a tapped notification is about after a cold start
- Stringify keyword tool-argument values at the svar edge
- Pin the status-bar padding of the chrome-less session screen
- Batch PIL shim drawing through one live imaging image
- Keep companion chrome when a notification opens a session
- Anchor magit transient band to its own hint bar
- Fall back to any healthy container engine in release-native
- Carry the vis-agent command through a source update
- Accept bare runtime words in vis-agent update
- Document Python layout-read warnings and venv interpreter resolution
- Skip credential prompts for automatically generated credentials
- release: update release notes for v0.1.27

### Package changes

#### com.blockether/vis
- Release v0.1.28 (95469bf91)
- Serve the installer and the vis-agent command as release assets (e1f106241)
- Crown the start menu with the Blockether yellow (49ccf1b15)
- Keep the start menu reading parked drafts when the menu is re-anchored (18eadb087)
- Add a dark-theme Vis logo and remove background color from transparent assets (ec8343973)
- Fix numpy and PIL sandbox shim gaps for image work (5d1944e16)
- Take the keyboard down before the attachment sheet (8f2a0f339)
- Delete a session without waiting on its live teardown (7d90486fb)
- Point the design-shots section at cap/shot! (d45ddf0e0)
- Make TUI screenshots one call and paint italic and underline like a terminal (367bbe19b)
- Build the OAuth file refresher lazily so its lock path is the user's (0ff2630a3)
- Re-anchor the start menu on resize instead of closing it (a859de278)
- Photograph where the Blockether yellow goes on the start menu (19416e983)
- Read the environment at runtime, not at native-image build time (0d980d92c)
- Give each machine a distinct colored indicator in the session list (e8b2b563e)
- Give every commit on main its own CI run (e819e86c4)
- Never cancel a CI run for the commit already on main (451fa1e36)
- Select the runtime an update names (a09ee8b9c)
- Clone the dev checkout on main when there is none (3f0f26627)
- Separate machines in the sessions list with air and a banner (ed538a7a4)
- Prove the canvas flush beats reflection, not a stopwatch (0bf4e7d20)
- Float sessions holding unsent work and keep their attachments (563738cdd)
- Offer none authentication in the paramiko shim SSH server (ca2d8e1b0)
- Make the urllib3 shim a package, not one flat module (297543cf0)
- Use a green background rather than green text for the live badge (86575fd5e)
- Rasterize captured TUI frames in Clojure, in the theme's own colours (7d62afb1b)
- Report the inspected session's turn and form-level failures (9f700957a)
- Ignore Wrangler local dev state (d05b62c20)
- Give the live count the unread badge's filled block, in green (6480d32d4)
- Refresh the companion incremental build info (0cdb59d82)
- Record svar 0.7.100 in the dependency audit (6b7b4cbaa)
- Judge the PIL pixel-read budget by canvas ratio, not wall clock (9641dffef)
- Report the real cause when a lazy Python shim fails to import (a60ade92e)
- Pin ruff at 0.3.4, whose reported version is the released one (36d8e805b)
- Limit turns with no provider output using a first-output timeout (6060ebdcc)
- Stop cancel from settling a live turn's durable row (0a92426f7)
- Keep attached CSV rows out of model context and rebuild the grid (0e4242f92)
- Bracket the live count in a scope chip (afa1480a1)
- Name the publisher's relay by default on the gateway too (774e9b99e)
- Show live and unread machine counts in the scope strip (31c4bb444)
- Let a device name the relay that sealed its grant (7a87cbf8f)
- Add ruled-grid and cell-inspector table design proposals (8781c07cf)
- Reformat the bs4 shim with ruff (161430165)
- Show unread as the filled badge, not a bare number (3abd1b858)
- Report rows changed from sqlite3 executemany (de25ca3f3)
- Make the urllib3 shim match urllib3 2.x behaviour (6c0f57375)
- Render tables through a vendored python-tabulate (943f7b74b)
- Page the CSV table viewer instead of filtering it (faf5f94ec)
- Show a chip's live count as a coloured (N) (5086b22cd)
- Keep an Android device Google only disliked one message from (9c803eff8)
- Decide a notification's size before a provider does (4a3d96cff)
- Add a vis-table design gallery variant (6500d3d2e)
- Show the selected relay and explain relay rejection (1e938b352)
- Make the requests and httpx shims behave like the real clients (fe5175e4b)
- Retry transient relay failures once and require HTTPS for delivery grants (63b849b87)
- Fetch the relay healthcheck URL the workflow was given (300444b66)
- Register through the relay when a machine holds no push key (8f0d4a259)
- Expose httpx.Response.elapsed in the sandbox shim (ea0f30b75)
- Calculate strict-tool cost from provider grammar capacity (b6e72492c)
- Render attached CSV as an interactive table in TUI and companion (6ea932a46)
- Grant the relay workflow only what a deploy needs (f39021e51)
- Bound the relay's request body and never leak a stack trace (84bd31f12)
- Stream iterable request bodies instead of form-encoding them (94970f570)
- Correct the APNs environment-retry comment for a stateless relay (e19c030d7)
- Seal the relay's grants and delete its database (1bdd8f5bd)
- Meter the relay's public routes before they can cost anything (a821eedb8)
- Deploy the relay from CI on every commit that touches it (56fe51321)
- Relay push through a grant so a gateway needs no signing key (e2b8afa2d)
- Size the fleet scope chips to the app control scale (33479369c)
- Keep sessions with unsent messages in the companion list as dirty rows (052ac305b)
- Accept a label caption on vis_attach and vis_attach_bytes (063e9fac0)
- Constrain sampling of the tools whose payload can be mis-serialized (b0b8699e5)
- Document red-then-green regression discipline and link regression tests to their issues (28c3efb05)
- Document that APNs and FCM credentials bind to the app build (21d1e8ba3)
- Identify Companion search as spanning machines (ab5bc6be4)
- Make struct_patch `match` a sub-expression selector under every locator (6d78ec191)
- Organize companion sessions by machine (ea200ee24)
- Keep a timed-out Python block's output and budget HTTP evals (7bc2c93e1)
- Derive per-tool strict sampling from the wire schema (14d11f638)
- Add companion design gallery for screenshotted UI proposals (8412114d8)
- Keep enforceable schema constraints on the model-facing wire (4b82fb470)
- Detect awaitables by type so BeautifulSoup survives auto-settle (4d21cb772)
- Name the sending gateway in every push alert (db80d9ad4)
- Accept a scheme-less gateway address in the connect form (a29819910)
- Paint authored line breaks in the companion thinking card (25988a469)
- Correct the tool-schema docstring: nothing re-validates inbound input (2537cc54b)
- Run the container gateway on the JVM instead of the native binary (bc473e2d1)
- Keep a shell command's own line structure in the COMMAND card (966352609)
- Coerce a stringified patch edits batch instead of refusing it (81730582e)
- Render a pending git call with the finished card's renderers (436cc17b0)
- Coerce reversed and non-positive cat windows instead of failing the read (d4e1c0c1f)
- Pin the Character/codePointAt registration every YAML read needs (39acd8439)
- Render a running native call with the finished card's own renderer (42dec7b04)
- Name the offending cat range window in the rejection message (bd36a7bfd)
- Render a running native call as its own op-card (d39ddf82b)
- Carry native input on every pending tool-call block (f4aafdc17)
- Pin svar 0.7.99 so provider responses are never interned (cf3e00bca)
- Default TUI frame renders to the bundled JetBrains Mono (8b379d1f1)
- Pass the requested font family through the PIL shim bridge (c591fd622)
- Probe GraalPy context health instead of matching exception text (15df749f7)
- Heal Python extension symbols whose context was torn down (a1654168c)
- Pin svar 0.7.98 so tool arguments are never interned (640085960)
- Narrow the tool-call door to model drift and extension EDN (7a5b76538)
- Bind the session environment for Python hook callbacks (133de48cc)
- Record the measured cost of dropping builder swap and heap limits (c13bb7fb9)
- Measure the wire image cap on the base64 payload (0dfa76363)
- Stamp every Python sandbox shim with __file__ and __version__ (a176541f4)
- Pin svar 0.7.97 for strings-only tool arguments (a8443d0d9)
- Drop launcher-owned runtime and update commands from the binary (555a52d75)
- Measure every outgoing image against the pixel limit (9782a139f)
- Normalize svar tool calls to strings at one engine door (583c359e8)
- Limit outgoing image dimensions for multi-image requests (5b8d5df2f)
- Pin the owned source checkout instead of cloning it (bf42529be)
- Cross the PIL draw bridge once per run and convert rasters without reflection (75f894a5a)
- Align the Magit transient panel with the dialog's bottom controls (b12b18a4c)
- Test that notification taps open the associated session (dab963288)
- Batch PIL draw ops into one cdylib call (ea08babc6)
- Open the session a tapped notification is about after a cold start (71ecc2a93)
- Stringify keyword tool-argument values at the svar edge (8b2363d15)
- Pin the status-bar padding of the chrome-less session screen (dc86aa54a)
- Batch PIL shim drawing through one live imaging image (9715dde2b)
- Keep companion chrome when a notification opens a session (bc36b82a9)
- Fall back to any healthy container engine in release-native (27d4e9be1)
- Carry the vis-agent command through a source update (69f2c71d8)
- Accept bare runtime words in vis-agent update (271f5f91f)
- Document Python layout-read warnings and venv interpreter resolution (031d08cb5)
- Skip credential prompts for automatically generated credentials (543df0972)
- release: update release notes for v0.1.27 (14db65ea6)

#### com.blockether/vis-channel-tui
- Make TUI screenshots one call and paint italic and underline like a terminal (367bbe19b)
- Align disclosure copy targets with their rendered content (c2cd40d3b)
- Read the environment at runtime, not at native-image build time (0d980d92c)
- Rasterize a bold run as bold, not as the mono face's only weight (46590f686)
- Use inverse text colors for vis-table card headers (52c059fab)
- Keep the vis-table card's row bands inside the frame (0e3fafe24)
- Dress the vis-table card as a sheet: muted rules, banded head, zebra rows (e5e38270e)
- Rasterize captured TUI frames in Clojure, in the theme's own colours (7d62afb1b)
- Render a vis-table preview as one stretched card (7d21dbd90)
- Cross-validate the vis-table pipeline on the TUI (a53af2392)
- Page the CSV table viewer instead of filtering it (faf5f94ec)
- Render attached CSV as an interactive table in TUI and companion (6ea932a46)
- Keep tool-authored blank lines inside op-card sections (f0207533b)
- Enforce queue retraction at the single queued-turn writer (62941ef45)
- Run settings MCP and provider verbs as magit transients (da6cf30f7)
- Make the TUI queue mirror survive repeats, cancels and acks (d7f582c78)
- Render a running native call with the finished card's own renderer (42dec7b04)
- Correct the queue-mirror identity docstring for optimistic rows (6fb63767b)
- Show a queued TUI submission the instant it is sent (a9324f3f9)
- Extract the magit transient into an embeddable component (cf9327a9e)
- Key the live render cache on a running call's display fields (15ef8f46d)
- Render a running native call as its own op-card (d39ddf82b)
- Guard TUI submissions in flight against double queueing (67ee89fe7)
- Move providers into TUI Settings (b789941f4)
- Default TUI frame renders to the bundled JetBrains Mono (8b379d1f1)
- Pass the requested font family through the PIL shim bridge (c591fd622)
- Cap rendered TUI frame PNGs at 1024px per side (396c0090d)
- Render TUI capture frames legibly and under a 2000px cap (7a9eb30be)
- Align the Magit transient panel with the dialog's bottom controls (b12b18a4c)
- Anchor magit transient band to its own hint bar (dcc6d81ec)
- Skip credential prompts for automatically generated credentials (543df0972)

#### com.blockether/vis-foundation-voice
- Read the environment at runtime, not at native-image build time (0d980d92c)

#### com.blockether/vis-language-clojure
- Read the environment at runtime, not at native-image build time (0d980d92c)
- Drop unresolvable fault locations from Clojure test results (bfb63ad9f)

#### com.blockether/vis-language-python
- Fail a Python lint/format target that holds no Python (6dc17beb0)
- Count the files a Python lint read, not the ones with findings (09383af1c)

#### com.blockether/vis-provider-anthropic
- Build the OAuth file refresher lazily so its lock path is the user's (0ff2630a3)
- Read the environment at runtime, not at native-image build time (0d980d92c)

#### com.blockether/vis-provider-github-copilot
- Read the environment at runtime, not at native-image build time (0d980d92c)

#### com.blockether/vis-provider-openai-codex
- Build the OAuth file refresher lazily so its lock path is the user's (0ff2630a3)
- Read the environment at runtime, not at native-image build time (0d980d92c)

#### com.blockether/vis-provider-openrouter
- Read the environment at runtime, not at native-image build time (0d980d92c)

#### com.blockether/vis-provider-zai
- Read the environment at runtime, not at native-image build time (0d980d92c)



## [v0.1.27] - 2026-08-03

### Changed
- Pin the Python interpreter from vis.yml and fix interpreter resolution
- Document --native as the released build with a self-built fallback
- Read API keys in a transient instead of a logo dialog
- Align root help columns and document runtime and config options
- Configure providers and models with magit transients
- Let a magit transient paint inside a host dialog's frame
- Expose project test environment consistently
- Retain selected live provider models
- Fix Bridge commit gate project selection
- Park timeout walls while human input is pending
- Release v0.1.27
- Rebuild the LLM router on /reload
- Give provider card limits their own row
- Stop the composer keyboard flickering after attaching media
- Extend the Magit transient panel to the dialog edges with a title margin
- Accept images up to 25MB over the gateway
- Build Linux release assets locally with a real version sha
- Keep a gateway notification choice even when that machine is unreachable
- Give every paired machine its own notification switch
- release: update release notes for v0.1.26

### Package changes

#### com.blockether/vis
- Pin the Python interpreter from vis.yml and fix interpreter resolution (1afda1c45)
- Document --native as the released build with a self-built fallback (338a8d4f7)
- Align root help columns and document runtime and config options (ba0311e57)
- Expose project test environment consistently (98b0e4b82)
- Park timeout walls while human input is pending (df4b3bad5)
- Release v0.1.27 (6374d3564)
- Rebuild the LLM router on /reload (a76e905f0)
- Stop the composer keyboard flickering after attaching media (a3b35fa59)
- Accept images up to 25MB over the gateway (c5a4f39c8)
- Build Linux release assets locally with a real version sha (f8447edbd)
- Keep a gateway notification choice even when that machine is unreachable (fa66a971d)
- Give every paired machine its own notification switch (fb5a62b45)
- release: update release notes for v0.1.26 (1cd946955)

#### com.blockether/vis-channel-tui
- Read API keys in a transient instead of a logo dialog (c79c52f69)
- Configure providers and models with magit transients (4279a17b1)
- Let a magit transient paint inside a host dialog's frame (609d503d6)
- Retain selected live provider models (6d9f91ef6)
- Give provider card limits their own row (985d90ad1)
- Extend the Magit transient panel to the dialog edges with a title margin (30fc5386e)

#### com.blockether/vis-foundation-bridge
- Fix Bridge commit gate project selection (03514779f)

#### com.blockether/vis-language-python
- Pin the Python interpreter from vis.yml and fix interpreter resolution (1afda1c45)
- Expose project test environment consistently (98b0e4b82)



## [v0.1.26] - 2026-08-03

### Changed
- Release v0.1.26
- Register the BigInteger constructors the image invokes reflectively
- Explain a torn-down Python context and break identical retry loops
- Unwrap host tool envelopes before crossing into extension Python
- Emit pytest terminal report and --junitxml from the sandbox shim
- Guarantee a terminal event for every launched gateway turn
- Teach python run_tests the project's declared layout
- Underline Markdown table links and test their click regions
- Make markdown links inside table cells clickable
- Record how a draft clone was actually made
- Let a jailed command reach the macOS Keychain
- Mount a workspace root only where it exists
- Paint a failed call's error line red
- Derive a background shell id from its command
- Settle a cancelled turn in one frame
- Record who cancelled a turn
- Record the typed human-input pause API in the changelog
- Reformat the tree and drop the ambiguous loop name in the issues example
- Cover human-input dialog queueing in the TUI state store
- Wrap dialog descriptions to rendered width and support narrow terminals
- Render optional dialog description above human-input fields
- Require snake_case keys at the Python human-input boundary
- Ask the clone what its fork skipped instead of mirroring the rules
- Document the no-root options for draft copy-on-write
- Document that btrfs drafts need root only once
- Enforce required human-input fields and mark them REQUIRED
- Document that one btrfs mount over a subdirectory enables drafts
- Give every human-input field a name, a label and a description
- Explain the copy-on-write filesystem drafts require
- Enforce human-input rules identically on the TUI and the app
- Stop tracking generated tsc buildinfo files
- Pick the podman machine that can hold the native builder
- Exclude filtered Yarn artifacts from draft deletion reports
- Render magit transient flags as toggles distinct from commands
- Build the linux-x64 release asset locally through Rosetta
- Cross-validate human input on the TUI and the companion app
- Stop counting a draft-generated ignored tree as an agent change
- Dismiss companion overlays when a session opens underneath them
- Refresh command-backed provider credentials on auth rejection
- Deliver human input requests to the companion app
- Never delete the trees a gitignore-aware fork skipped
- Render human-input dialog with canonical TUI painters
- Wire the human-input dialog into the TUI screen
- Add the TUI human-input dialog renderer
- Make the python_execution helper rule imperative
- Build the local linux-arm64 asset with podman as well as docker
- Ship GraalPy language resources beside the native runtime
- Flag off-wire scopes in the session_fold card
- Isolate drafted sessions from configured filesystem roots
- Add typed human-input pause API for extensions
- Drop monorepo release note and extending link from README
- Render a pending shell call as its shell block
- Give the x64 native builder the heap its analysis measurably needs
- Keep the composer keyboard across native picker and camera sheets
- Make pushing verified work a repo contract
- Add a Magit-style --no-verify switch to the TUI commit transient
- fix(ios): ask App Store Connect for the relationship it is matched by
- release: update release notes for v0.1.25

### Package changes

#### com.blockether/vis
- Release v0.1.26 (89df19352)
- Register the BigInteger constructors the image invokes reflectively (ac67464c7)
- Explain a torn-down Python context and break identical retry loops (632247f3a)
- Unwrap host tool envelopes before crossing into extension Python (e95dcf997)
- Emit pytest terminal report and --junitxml from the sandbox shim (b8f5b580f)
- Guarantee a terminal event for every launched gateway turn (f879b7825)
- Teach python run_tests the project's declared layout (c02a64918)
- Record how a draft clone was actually made (bd51f3649)
- Let a jailed command reach the macOS Keychain (ae2f2a76b)
- Mount a workspace root only where it exists (619ff91eb)
- Derive a background shell id from its command (d77cee07c)
- Record who cancelled a turn (4ffc57709)
- Record the typed human-input pause API in the changelog (3ba586e5b)
- Reformat the tree and drop the ambiguous loop name in the issues example (f7046766e)
- Render optional dialog description above human-input fields (d84392570)
- Require snake_case keys at the Python human-input boundary (609374929)
- Ask the clone what its fork skipped instead of mirroring the rules (ad00c209c)
- Document the no-root options for draft copy-on-write (c397c6327)
- Document that btrfs drafts need root only once (f61be0fe3)
- Enforce required human-input fields and mark them REQUIRED (46bb32041)
- Document that one btrfs mount over a subdirectory enables drafts (d3461ecf5)
- Give every human-input field a name, a label and a description (bc7b618e9)
- Explain the copy-on-write filesystem drafts require (782f4d5c4)
- Enforce human-input rules identically on the TUI and the app (3633dabcb)
- Stop tracking generated tsc buildinfo files (4ec7b78dd)
- Pick the podman machine that can hold the native builder (ac1ddcabe)
- Exclude filtered Yarn artifacts from draft deletion reports (024bfc742)
- Build the linux-x64 release asset locally through Rosetta (e756ef8fe)
- Cross-validate human input on the TUI and the companion app (f00138072)
- Stop counting a draft-generated ignored tree as an agent change (9febe38bd)
- Dismiss companion overlays when a session opens underneath them (0b0efcecf)
- Refresh command-backed provider credentials on auth rejection (7037440d5)
- Deliver human input requests to the companion app (a0ce6fa32)
- Never delete the trees a gitignore-aware fork skipped (86b30737a)
- Make the python_execution helper rule imperative (745f7917a)
- Build the local linux-arm64 asset with podman as well as docker (165b65445)
- Ship GraalPy language resources beside the native runtime (d37c55e2e)
- Flag off-wire scopes in the session_fold card (f315a8b80)
- Isolate drafted sessions from configured filesystem roots (22548058d)
- Add typed human-input pause API for extensions (d1eeb3221)
- Drop monorepo release note and extending link from README (96e0f910c)
- Render a pending shell call as its shell block (7abe19cda)
- Give the x64 native builder the heap its analysis measurably needs (9ec55ca33)
- Keep the composer keyboard across native picker and camera sheets (a77c5ff85)
- Make pushing verified work a repo contract (4da60f138)
- fix(ios): ask App Store Connect for the relationship it is matched by (aa92c592e)
- release: update release notes for v0.1.25 (c22ad7f0b)

#### com.blockether/vis-channel-tui
- Underline Markdown table links and test their click regions (0270524f4)
- Make markdown links inside table cells clickable (71f3950a5)
- Paint a failed call's error line red (ed0eccaa8)
- Settle a cancelled turn in one frame (9730a9d02)
- Cover human-input dialog queueing in the TUI state store (24ef40908)
- Wrap dialog descriptions to rendered width and support narrow terminals (483947fd6)
- Render optional dialog description above human-input fields (d84392570)
- Enforce required human-input fields and mark them REQUIRED (46bb32041)
- Give every human-input field a name, a label and a description (bc7b618e9)
- Enforce human-input rules identically on the TUI and the app (3633dabcb)
- Render magit transient flags as toggles distinct from commands (0baca3543)
- Cross-validate human input on the TUI and the companion app (f00138072)
- Render human-input dialog with canonical TUI painters (4cd3c8ae3)
- Wire the human-input dialog into the TUI screen (5ecfb8fbc)
- Add the TUI human-input dialog renderer (1c8ca4172)
- Render a pending shell call as its shell block (7abe19cda)
- Add a Magit-style --no-verify switch to the TUI commit transient (fdcb547b2)

#### com.blockether/vis-language-python
- Teach python run_tests the project's declared layout (c02a64918)

#### com.blockether/vis-persistance-sqlite
- Record how a draft clone was actually made (bd51f3649)
- Isolate drafted sessions from configured filesystem roots (22548058d)

#### com.blockether/vis-workspace-rift
- Record how a draft clone was actually made (bd51f3649)
- Ask the clone what its fork skipped instead of mirroring the rules (ad00c209c)



### Added

- human-input: let extensions ask typed questions with vis.ask or vis/request-human-input!. TUI, gateway and Companion present the same fields, validation, submit and cancel actions. Supported fields include plaintext, password, multiline, select, multiselect and checkbox. Require snake_case keys and enforce is_required across clients and HTTP. Cancellation and timeout return a falsey Answer with a reason. Passwords return opaque vis-secret handles; reveal resolves them in-process and forget removes them. Documented in resources/vis-docs/extending.md.

- config: add conditional filesystem roots using when.os, when.exists and optional. Omit roots unavailable on the current host before building the jail, including their allow-list references. Doctor reports conditional skips as info and missing required paths as warnings.
- config: allow explicitly declared macOS Mach services for confined children. The keychain option grants required security services and keychain-directory access while excluding those directories from default search. Additional services require explicit names; access remains denied by default and errors identify missing permissions.

### Changed

- change(drafts): persist rift 0.0.10-10's actual copy mechanism as workspace_mechanism: btrfs, reflink, apfs, worktree or copy. Store NULL when the backend does not report it; existing drafts remain usable.

- change(drafts): use rift 0.0.10-9's recorded pruned paths rather than duplicating backend filter rules. Preserve tracked artifact directories and matching Git status. Older clones without a marker use the source repository's ignore rules.

### Fixed

- fix(native-image): register BigInteger(String) and BigInteger(String,int) constructors in reachability metadata. This fixes YAML integer parsing and tools.reader failures in native commands outside the repository root; tests enforce both registrations.

- fix(drafts): exclude paths omitted during cloning from the deletion diff used by /draft apply. Ignored and generated directories absent from gitignore-aware forks no longer cause deletion of source-repository files.

- fix(drafts): exclude untracked, ignored files generated within a draft from changed-paths and /draft apply. Force-added tracked files remain included.

- fix(drafts): prevent /draft apply from deleting committed Yarn artifact paths omitted by the fork, including .yarn/cache, unplugged, install-state.gz and build-state.yml. Continue reporting actual deletions in patches and releases.

### Documentation

- docs: document the per-root `draft` policy (`shared`, `copy-only`,
  `copy-and-apply`, `not-allowed`) in `resources/vis-docs/configuration.md`,
  `resources/vis-docs/sandbox.md`, and `resources/vis-docs/drafts.md`, replacing
  the stale claim that filesystem roots are not draft-specific.

## [v0.1.25] - 2026-08-03

### Changed
- release: v0.1.25
- Keep generated audit dates stable during content checks
- perf(drafts): clone gitignore-aware trees by bumping rift to 0.0.10-8
- Cover nested edits and deletions in the draft apply! round-trip
- Continue queued work after provider timeouts
- Pin the wrapped-401 cooldown with a test
- Detect 401 responses in wrapped router failure attempts
- Name cat's own key when a batch entry is malformed
- Trust a corporate CA without patching the JDK
- Prune build directories at any depth, not just the tree root
- Drop the OPEN pill from session list rows
- Regenerate the audit inventory for svar 0.7.96
- Stop op hooks from killing the call they only observe
- Name the draft that carries my uncommitted changes
- Read the credential verdict off the attempts, not the wrapper
- Open the app from the share extension with the modern selector
- Speak of stopping and starting a REPL, never restarting it
- Name the container in the git tool's raw-result contract
- Renumber provider priority whenever the router is reordered
- Read the routing attempts off the live throwable
- Let a provider fetch its key from a command instead of an env var
- Stop calling a dropped connection a rejection
- Revert retry handling for connection timeouts with status codes
- Bind skill as a Python verb beside its native tool
- Retire the restart op from REPL and resource lifecycle
- Stop the environment running code before the jail exists
- Format the pack-owned scan the way zprint wants it
- Retry connection timeouts that include a status code
- Implement parallel scanning in the language pack
- Stop a child's Ctrl-C from killing the gateway
- Report gateway termination causes
- Compile the lint target without ever running it
- Find the needle in a 20 MB file, and stop sweeping forever
- Never let the audit record downgrade a license it already vetted
- Retry every App Store Connect call, not only the two that failed
- One attachment control in the composer, not two
- Do not lose a release to one 401 from Apple
- Sign with the distribution identity the keychain actually has
- Sign archives manually rather than generating certificates in CI
- Name a profile for every bundle, or export automatically
- Export the archive even when only the app has a pinned profile
- audit: read imaging 0.1.7 license and size from the published artifact
- Move the imaging pin to 0.1.7 and lock the pptx shim against it
- Set the evaluation timeout above the maximum allowed shell wait
- Offer "Start the session in" when the TUI opens a new session
- Test the companion share intake, and pin its dependencies exactly
- test(pptx): lock the imaging 0.1.6 chart part, picture crop and read-back
- Track raw io.FileIO and host sqlite3 descriptors
- Document shell wait n and until limits
- Accept system shares into the companion composer
- test(mcp): assert the kill brake by pool state, not by an exact connect log
- test(sandbox): make the fd hardening cases actually discriminate
- test(sandbox): pin fd reclamation against every open door
- test: prove parallel OAuth refresh by overlap, not wall-clock
- Reclaim and cap sandbox Python file descriptors
- chore: com.blockether/imaging 0.1.6 — pptx shim round-trip asserted unconditionally
- fix(shell): recover from descriptor exhaustion instead of blaming the JDK
- test(editing): pin struct_index/cat ranges parity for absent, empty and bad shapes
- refactor(prompt): keep the sleep/poll prohibition only in the tool description
- feat(editing): accept [-1, -1] as cat/struct_index whole-file sentinel
- refactor(python): read pyproject table headers with the tree-sitter TOML grammar
- fix(python): detect uv by TOML table header, not substring
- feat(python): name the undeclared src import root when pytest collection fails
- fix(test): gate the pptx re-open assertion on the resolved imaging reader
- fix(audit): keep the generator's prose in sync and refresh the inventory
- test(python): lock pytest node-id selection and --collect-only
- feat(prompt): make reproduction REPL-first and keep it as a test
- fix(test): lock the fold card on bin/vis-agent
- fix(python): support pytest node-id selection and --collect-only
- fix(shell): capture streams whole and clip only the card
- fix(python): honor explicit run_tests targets and never green an empty run
- fix(python): re-expand folded kwargs for Python-backed tool symbols
- fix(shell): require until for wait and report exited processes accurately
- chore(deps): bump tree-sitter-language-pack to 1.12.3-blockether.38
- fix(companion): one owner for transcript scroll anchoring
- fix(mcp,acp): string-keyed session-server results, like every MCP surface
- feat(shell): wait for a background job's condition, not a guessed clock
- fix(routing): keep both halves of a session model pin canonical
- fix(mcp): refuse an unauthorized OAuth server instead of blocking on a browser
- fix(config,cli): render a vis.yml provider id verbatim, never capitalized
- fix(companion): follow the gateway's session.model_updated broadcast
- fix(mcp,routing): total JSON-RPC encoding, headless MCP OAuth, pin fixes
- docs(site): describe the mechanism directly in site headings
- fix(companion): keep the reader's line by anchoring an element, not a height
- test(loop): pin the auth cooldown and the pinned-model router
- fix(providers): log out a key-only provider by clearing its key, keeping its entry
- chore(cli,structural): formatter reflow and reflection hints
- docs(readme): lead with Clojars and license, drop build and allowlist sections
- test(loop): mcp exposes one mcp__call verb, server-only lists schemas
- feat(companion,install): camera capture, install script as a release asset, documented Clojars
- fix(loop): resolve provider credentials per request to handle OAuth token rotation
- release: update release notes for v0.1.24

### Package changes

#### com.blockether/vis
- release: v0.1.25 (158cc2df0)
- Keep generated audit dates stable during content checks (cccd0fefd)
- perf(drafts): clone gitignore-aware trees by bumping rift to 0.0.10-8 (3015f6ce5)
- Cover nested edits and deletions in the draft apply! round-trip (9990742ff)
- Continue queued work after provider timeouts (346f09bed)
- Pin the wrapped-401 cooldown with a test (3ed40ced7)
- Detect 401 responses in wrapped router failure attempts (086d0c166)
- Name cat's own key when a batch entry is malformed (dd2b1d88a)
- Trust a corporate CA without patching the JDK (ca46cc9c5)
- Prune build directories at any depth, not just the tree root (04f8f9ef3)
- Drop the OPEN pill from session list rows (479635c2a)
- Regenerate the audit inventory for svar 0.7.96 (eee605167)
- Stop op hooks from killing the call they only observe (14a594dee)
- Name the draft that carries my uncommitted changes (a883c1d94)
- Read the credential verdict off the attempts, not the wrapper (be3daff6a)
- Open the app from the share extension with the modern selector (4e2876853)
- Speak of stopping and starting a REPL, never restarting it (866b981e2)
- Name the container in the git tool's raw-result contract (44b2b4c34)
- Renumber provider priority whenever the router is reordered (b778185e3)
- Read the routing attempts off the live throwable (4bcf77594)
- Let a provider fetch its key from a command instead of an env var (2fd49ce1a)
- Stop calling a dropped connection a rejection (4ff5d0f6d)
- Revert retry handling for connection timeouts with status codes (c349c707a)
- Bind skill as a Python verb beside its native tool (dfbb1e3b4)
- Retire the restart op from REPL and resource lifecycle (5921c471c)
- Stop the environment running code before the jail exists (a7c0648b0)
- Format the pack-owned scan the way zprint wants it (3ae016e97)
- Retry connection timeouts that include a status code (712ee9f7a)
- Implement parallel scanning in the language pack (dfc7ed12c)
- Stop a child's Ctrl-C from killing the gateway (56ae91192)
- Report gateway termination causes (0e6df3101)
- Find the needle in a 20 MB file, and stop sweeping forever (49302325b)
- Never let the audit record downgrade a license it already vetted (5995096f0)
- Retry every App Store Connect call, not only the two that failed (b097a6d1a)
- One attachment control in the composer, not two (a5a2c2c61)
- Do not lose a release to one 401 from Apple (64c6f5612)
- Sign with the distribution identity the keychain actually has (87cb8f2c4)
- Sign archives manually rather than generating certificates in CI (b5ad3c947)
- Name a profile for every bundle, or export automatically (87dae362f)
- Export the archive even when only the app has a pinned profile (4fc4a2136)
- audit: read imaging 0.1.7 license and size from the published artifact (34333c540)
- Move the imaging pin to 0.1.7 and lock the pptx shim against it (70435b2f8)
- Set the evaluation timeout above the maximum allowed shell wait (7c4fb70c1)
- Test the companion share intake, and pin its dependencies exactly (0d88054b9)
- test(pptx): lock the imaging 0.1.6 chart part, picture crop and read-back (2922d5d00)
- Track raw io.FileIO and host sqlite3 descriptors (bd08a4061)
- Document shell wait n and until limits (a0680bbb7)
- Accept system shares into the companion composer (1b572e7f0)
- test(mcp): assert the kill brake by pool state, not by an exact connect log (95a072020)
- test(sandbox): make the fd hardening cases actually discriminate (7a5daf39e)
- test(sandbox): pin fd reclamation against every open door (746804d33)
- test: prove parallel OAuth refresh by overlap, not wall-clock (bcaf6d840)
- Reclaim and cap sandbox Python file descriptors (61505abe2)
- chore: com.blockether/imaging 0.1.6 — pptx shim round-trip asserted unconditionally (e71d6dcf2)
- fix(shell): recover from descriptor exhaustion instead of blaming the JDK (43e23a515)
- test(editing): pin struct_index/cat ranges parity for absent, empty and bad shapes (9fd9d014c)
- refactor(prompt): keep the sleep/poll prohibition only in the tool description (1a48581aa)
- feat(editing): accept [-1, -1] as cat/struct_index whole-file sentinel (464dc6c86)
- feat(python): name the undeclared src import root when pytest collection fails (194487fd3)
- fix(test): gate the pptx re-open assertion on the resolved imaging reader (cdfaaf299)
- fix(audit): keep the generator's prose in sync and refresh the inventory (be1c2b9d6)
- test(python): lock pytest node-id selection and --collect-only (2c8aa3d42)
- feat(prompt): make reproduction REPL-first and keep it as a test (e5809ae68)
- fix(test): lock the fold card on bin/vis-agent (e22406e5d)
- fix(python): support pytest node-id selection and --collect-only (1be741e74)
- fix(shell): capture streams whole and clip only the card (e31fc62f9)
- fix(python): honor explicit run_tests targets and never green an empty run (66d90e4e3)
- fix(python): re-expand folded kwargs for Python-backed tool symbols (0fdf52d91)
- fix(shell): require until for wait and report exited processes accurately (4d01e8db2)
- chore(deps): bump tree-sitter-language-pack to 1.12.3-blockether.38 (7d7e0d625)
- fix(companion): one owner for transcript scroll anchoring (14c0e51fd)
- fix(mcp,acp): string-keyed session-server results, like every MCP surface (82aba80ba)
- feat(shell): wait for a background job's condition, not a guessed clock (574cdc5a7)
- fix(routing): keep both halves of a session model pin canonical (dcfede359)
- fix(mcp): refuse an unauthorized OAuth server instead of blocking on a browser (0ccba71f2)
- fix(config,cli): render a vis.yml provider id verbatim, never capitalized (a838d9ea1)
- fix(companion): follow the gateway's session.model_updated broadcast (f8177e8db)
- fix(mcp,routing): total JSON-RPC encoding, headless MCP OAuth, pin fixes (a10ba6158)
- docs(site): describe the mechanism directly in site headings (8cfd79373)
- fix(companion): keep the reader's line by anchoring an element, not a height (4c4c4b17e)
- test(loop): pin the auth cooldown and the pinned-model router (aa386b0b4)
- fix(providers): log out a key-only provider by clearing its key, keeping its entry (1a3a9c382)
- chore(cli,structural): formatter reflow and reflection hints (fa5a4f00d)
- docs(readme): lead with Clojars and license, drop build and allowlist sections (4718fc6b5)
- test(loop): mcp exposes one mcp__call verb, server-only lists schemas (54f90c31e)
- feat(companion,install): camera capture, install script as a release asset, documented Clojars (76183368d)
- fix(loop): resolve provider credentials per request to handle OAuth token rotation (9147f7379)
- release: update release notes for v0.1.24 (bed466948)

#### com.blockether/vis-channel-tui
- Retire the restart op from REPL and resource lifecycle (5921c471c)
- Offer "Start the session in" when the TUI opens a new session (e902804f9)
- fix(routing): keep both halves of a session model pin canonical (dcfede359)
- fix(providers): log out a key-only provider by clearing its key, keeping its entry (1a3a9c382)
- feat(companion,install): camera capture, install script as a release asset, documented Clojars (76183368d)

#### com.blockether/vis-language-clojure
- Speak of stopping and starting a REPL, never restarting it (866b981e2)
- Retire the restart op from REPL and resource lifecycle (5921c471c)
- Compile the lint target without ever running it (47cd48924)

#### com.blockether/vis-language-python
- Retire the restart op from REPL and resource lifecycle (5921c471c)
- refactor(python): read pyproject table headers with the tree-sitter TOML grammar (0e78932c8)
- fix(python): detect uv by TOML table header, not substring (a6eb925d3)
- fix(python): honor explicit run_tests targets and never green an empty run (66d90e4e3)

#### com.blockether/vis-language-typescript-bun
- Retire the restart op from REPL and resource lifecycle (5921c471c)

#### com.blockether/vis-persistance-sqlite
- feat(companion,install): camera capture, install script as a release asset, documented Clojars (76183368d)

#### com.blockether/vis-workspace-rift
- perf(drafts): clone gitignore-aware trees by bumping rift to 0.0.10-8 (3015f6ce5)
- Prune build directories at any depth, not just the tree root (04f8f9ef3)



### Changed

- perf(drafts): pin rift 0.0.10-8 for gitignore-aware cloning. Skip generated output while preserving force-added paths and .git. Repository fork time decreases from about 3.8 seconds to 0.7 seconds with matching Git status.
- chore(deps): bump tree-sitter-language-pack to 1.12.3-blockether.38 — reference
  search runs as one native batch walk, no longer matches names written inside
  string literals or comments (rename included), and the shared native library
  cache is now safe for many concurrent vis sessions/processes

## [v0.1.24] - 2026-08-02

### Changed
- release: v0.1.24
- feat(mcp): manage MCP servers and their OAuth from the companion and the TUI
- fix(release): preserve release notes when main advances and add v0.1.23 notes
- test(ls): pin the warm-index fast path and recursive listing order

### Package changes

#### com.blockether/vis
- release: v0.1.24 (a56ad6009)
- feat(mcp): manage MCP servers and their OAuth from the companion and the TUI (139cdc801)
- fix(release): preserve release notes when main advances and add v0.1.23 notes (57693dc17)
- test(ls): pin the warm-index fast path and recursive listing order (ccbd03009)

#### com.blockether/vis-channel-tui
- feat(mcp): manage MCP servers and their OAuth from the companion and the TUI (139cdc801)
- test(ls): pin the warm-index fast path and recursive listing order (ccbd03009)

#### com.blockether/vis-persistance-sqlite
- test(ls): pin the warm-index fast path and recursive listing order (ccbd03009)



## [v0.1.24] - 2026-08-02

### Added

- mcp: expose server start, stop and authentication lifecycle through the gateway, Companion Settings and a matching TUI dialog. Browser sign-in is available during connection setup.

### Fixed

- bs4 shim: match BeautifulSoup 4.12's TypeError for None input. Verify soupsieve and tree-builder behavior against beautifulsoup4 4.12.3 and soupsieve 2.5.
- release: the workflow's "Commit release notes" step rebases onto
  `origin/main` and retries, so a `main` that moved during the run no longer
  fails the release job and skips the mobile release with it.

- persistence: detect database replacement by filesystem device/inode identity rather than size and modification time. Normal WAL checkpoints no longer trigger repeated SQLite pool closure, leaked housekeeping threads or SIGBUS during live queries.

## [v0.1.23] - 2026-08-02

### Changed

- release: v0.1.23
- test: cover external-opener, notifications and serial-batch
- perf(ls): serve directory listings from the warm fff index
- fix(acp): answer `cancelled` when the cancel itself throws, and bind cancels to turn numbers
- fix(companion): resume live turns from existing session rows
- feat(drafts): a draft can start from your last commit, not your dirty tree
- fix(cli): keep runtime/update in the launcher and reject unknown flags
- fix(acp): refuse phantom resumes and walk tool arguments iteratively
- fix(launcher): dev names one checkout, never a silent substitute
- docs(changelog): record the coherent vis-agent runtime surface
- Advertise cat's directory listing (ls) and compress native tool prose
- chore: vis-agent runtime docs, ACP concurrency fixes, bs4 fidelity, companion polish
- feat(rewind): add /rewind with context reporting
- Compress fs tool reference prose
- Ratchet the native tool prose budget to 1250
- Compress shell and grep reference prose
- Compress structural tool reference prose
- docs(runtime): document release-following default and dev mode precisely
- Compress the core system prompt and ratchet its budget
- feat(launcher): follow releases by default, opt in to dev mode
- chore: include pending foundation, gateway, TUI and Companion changes
- fix(loop): align the overflow-rescue tests with graduated folding
- refactor(installer): drop pre-bundle release asset fallback
- fix: bs4 4.12 serialization fidelity and preflight context-overflow recovery
- feat: unify the vis-agent installer and harden reconnect/teardown paths
- fix(shims): restore two-space prettify indent in the bs4 shim
- feat: launcher restructure, provider relogin fix, and shim/docs refresh
- fix(release): close mobile lineage guards
- feat(shell): add background job completion waits
- style: normalize sqlite test formatting
- feat: improve companion session details and runtime support
- feat(ui): show running raw invocation only for shell and python_execution
- release: update release notes for v0.1.22

### Added

- drafts: add /draft clean <label> and the equivalent Companion option to fork committed HEAD without uncommitted changes. Record omitted paths so later apply operations preserve original work. Reject repositories without a commit.

### Changed

- launcher: `vis-agent` is one coherent surface — run Vis, `vis-agent runtime
  show|use native|jvm|dev|auto`, and `vis-agent update [--native|--jvm|--dev]
  [--rebuild] [vX.Y.Z|<ref>]`. Vis follows releases by default and `dev` is the
  only runtime that follows a moving branch.
- installer: `bin/install-vis-agent --runtime native|jvm` installs the wrapper
  and lets it acquire its own runtime, so wrapper and runtime cannot drift.

### Removed

- launcher: the `--source` alias, the `--jar` tombstone, the wrapper-owned
  `native`/`uber` build commands, `VIS_SOURCE_DIR`, and `VIS_LOCAL_BIN_DIR`.
- installer: `bin/install-source` (use `install-vis-agent --runtime jvm`).
- state: `~/.vis/source-dir`, `~/.vis/sourcecode`, `~/.vis/install/mode`, and
  `~/.vis/install/sha`. Runtime state is now `~/.vis/runtime` plus
  `~/.vis/install/{vis-agent-native,src,ref}`.

### Fixed

- sandbox: track writable GraalPy file handles weakly and flush them before tool calls and at block completion. Writes from handles dropped without close now reach disk instead of remaining buffered.
- git tool: insert --verbose before git add's -- separator, preventing it from being treated as a pathspec.
- launcher: `vis-agent update --native|--jvm|--dev` reaches the update path
  again; the launch-flag parser previously discarded those flags. A final
  `[[ … ]] && cmd` no longer makes a successful `runtime use` exit 1.
- launcher: the `dev` runtime names one checkout. When `$VIS_DEV_CHECKOUT` does
  not hold one, `vis-agent` now says so instead of silently running whichever
  checkout the launcher happens to sit in.
- cli: `runtime` and `update` are listed by `vis-agent --help` and are owned by
  the launcher, so the binary no longer advertised a second, different `update`
  that failed on its own documented flag.
- cli: a mistyped one-shot flag is refused instead of being glued into the
  prompt. `vis-agent --modle gpt-5 "task"` used to run with the DEFAULT model
  and a polluted prompt; it now exits 2 naming the flag. A value flag left
  without a value is refused the same way, `--verbose`/`-v` are consumed as
  debug flags, and `--` ends flag parsing for prompts that start with dashes.
- launcher: `runtime use` and JVM/dev launches report a missing runtime,
  missing `clojure`, or missing `java` with the command that fixes it, instead
  of exiting 127 from `exec`.
- launcher: stop wrapper flag parsing at -- so later runtime/profiling flags remain prompt text. Reject runtime use combined with --native, --jvm or --dev rather than ignoring a flag.
- launcher: persisting a runtime verifies the write, so a `VIS_HOME` that is a
  file, a `~/.vis/runtime` that is a directory, or an unwritable home reports
  the path it could not write instead of claiming "runtime is now …".
- cli: a value flag rejects a blank, `--`, or flag-shaped value. `--model ""`
  used to run the default model and `--model --json task` used to request a
  model literally named `--json`.
- cli: two output modes at once (`--json --code`, `--stream-json --code`, …) are
  refused instead of silently honouring one and dropping the other, and an
  unusable `--db` path is named instead of surfacing a raw SQLite pool error.
- cli: `--help` described `--persist` as the opposite of what it does, twice.

## [v0.1.22] - 2026-08-01

### Changed
- release: v0.1.22
- feat(companion): label session usage stats as meta rows
- feat: canonical MCP transports plus video/media attachment support
- Compress Clojure capability prompt guidance
- Deduplicate run_tests description against its schema
- Restore REPL lifecycle ownership wording
- Tighten REPL facade reference docs
- Tighten language facade tool descriptions
- Tighten language facade reference docs
- Further reduce language capability prompt
- Reduce language facade schema prose
- Reduce REPL start reference docs
- Reduce REPL evaluation reference docs
- Reduce external REPL reference docs
- Reduce linter reference docs
- Reduce test runner reference docs
- Reduce formatter reference docs
- Reduce language capability prompt
- Reduce REPL stop tool surface
- Reduce formatter tool surface
- Reduce lint tool surface
- Reduce external REPL connection surface
- Reduce REPL evaluation tool surface
- Reduce test runner tool surface
- Reduce REPL lifecycle tool surface
- Reduce delete helper surface
- Reduce copy helper surface
- Reduce structural rename tool surface
- Reduce write tool surface
- Reduce filesystem tool surface
- Reduce patch tool surface
- Reduce cat tool surface
- Reduce structural node tool surface
- Reduce structural patch tool surface
- Reduce struct index tool surface
- Reduce grep tool surface
- Reduce Vis docs reference text
- Improve terminal media support and editor search
- Reduce introspection reference docs
- Reduce MCP reference docs
- Reduce Git reference docs
- Reduce search reference docs
- Reduce shell reference docs
- Reduce Bridge tool discovery docs
- Reduce search extension discovery docs
- Reduce Clojure language extension discovery docs
- Reduce Python language extension discovery docs
- Reduce Bun language extension discovery docs
- Reduce introspection extension discovery docs
- Reduce harness extension discovery docs
- Reduce Git extension discovery docs
- Reduce shell extension discovery docs
- Reduce MCP extension discovery docs
- Reduce foundation extension discovery docs
- Reduce YAML extension discovery docs
- Reduce Nippy extension discovery docs
- Reduce HTTPX extension discovery docs
- Reduce requests extension discovery docs
- Reduce urllib3 extension discovery docs
- Improve companion, gateway, TUI, and file attributes
- Reduce attachment extension discovery docs
- Reduce Ruff extension discovery docs
- Reduce BeautifulSoup extension discovery docs
- Reduce TOML extension discovery docs
- Reduce timezone extension discovery docs
- Reduce pytest extension discovery docs
- Reduce NumPy extension discovery docs
- Reduce tabulate extension discovery docs
- Reduce pandas extension discovery docs
- Reduce FontTools extension discovery docs
- Reduce SQLite extension discovery docs
- Reduce XlsxWriter extension discovery docs
- Reduce PPTX extension discovery docs
- Reduce Paramiko extension discovery docs
- Reduce Matplotlib extension discovery docs
- Reduce Pillow extension discovery docs
- Reduce attachment shim discovery docs
- Reduce SQLite shim discovery docs
- Reduce tabulate shim discovery docs
- Reduce requests shim discovery docs
- Reduce BeautifulSoup shim discovery docs
- Reduce urllib3 shim discovery docs
- Reduce TOML shim discovery docs
- Reduce PPTX shim discovery docs
- Reduce YAML shim discovery docs
- Reduce timezone shim discovery docs
- Reduce XlsxWriter shim discovery docs
- Reduce pandas shim discovery docs
- Reduce HTTPX shim discovery docs
- Reduce FontTools shim discovery docs
- Reduce NumPy shim discovery docs
- Reduce Ruff shim discovery docs
- Reduce PIL shim discovery docs
- Reduce Nippy shim discovery docs
- Reduce matplotlib shim discovery docs
- Reduce pytest shim discovery docs
- Reduce Paramiko shim discovery docs
- Reduce attachment shim tool docs
- Reduce sandbox discovery tool docs
- Reduce sandbox helper tool docs
- Use FFF for directory listings
- Reduce Bridge tool surfaces
- Reduce introspection tool surfaces
- Reduce skill tool surface
- Reduce Git tool surface
- Reduce shell tool surface
- Reduce language facade tool surfaces
- Reduce node and filesystem tool surfaces
- Reduce mutation tool surfaces
- Reduce read tool surfaces
- Reduce struct index tool surface
- Reduce session fold tool surface
- refactor(tools): compact engine native contracts
- refactor(tools): compact research search contract
- refactor(tools): compact MCP contracts
- refactor(tools): compact repl lifecycle contract
- fix(companion): make iOS release validation authoritative
- feat(companion): modernize empty session state
- Improve attachment picker cancellation copy
- refactor(tools): clarify native tool contracts
- fix(companion): build iOS releases with Xcode 26
- fix(companion): install App Store profile in CI
- fix(companion): install iOS signing identity in CI
- fix(companion): authenticate Xcode archive export
- fix(companion): scaffold native projects in clean CI
- refactor: consolidate session introspection
- feat(companion): separate application settings
- docs(companion): document beta as the default Play track
- fix(companion): recover Play releases without reuploading
- release: update release notes for v0.1.21

### Package changes

#### com.blockether/vis
- release: v0.1.22 (c528fe794)
- feat(companion): label session usage stats as meta rows (63cf04ccb)
- feat: canonical MCP transports plus video/media attachment support (e2700372f)
- Compress Clojure capability prompt guidance (6bdb4c566)
- Deduplicate run_tests description against its schema (d8be51283)
- Restore REPL lifecycle ownership wording (149421651)
- Tighten REPL facade reference docs (8f35957da)
- Tighten language facade tool descriptions (699c68fe7)
- Tighten language facade reference docs (3467c5928)
- Further reduce language capability prompt (ff8001bf0)
- Reduce language facade schema prose (b88d5993b)
- Reduce REPL start reference docs (1fb581a28)
- Reduce REPL evaluation reference docs (04fcf5795)
- Reduce external REPL reference docs (3a7c50a49)
- Reduce linter reference docs (ee1efe770)
- Reduce test runner reference docs (3adefde76)
- Reduce formatter reference docs (5e7d13491)
- Reduce language capability prompt (07a9b7a18)
- Reduce REPL stop tool surface (75e8bc4d6)
- Reduce formatter tool surface (6250424d6)
- Reduce lint tool surface (e1d11eab0)
- Reduce external REPL connection surface (689d2245d)
- Reduce REPL evaluation tool surface (2bb3cce44)
- Reduce test runner tool surface (0034f6a1f)
- Reduce REPL lifecycle tool surface (c98e8fe19)
- Reduce delete helper surface (611a19903)
- Reduce copy helper surface (8f7e6d014)
- Reduce structural rename tool surface (bd4db7e04)
- Reduce write tool surface (d60e8ca32)
- Reduce filesystem tool surface (e730bf178)
- Reduce patch tool surface (1032ffef6)
- Reduce cat tool surface (57a7da25a)
- Reduce structural node tool surface (63007676a)
- Reduce structural patch tool surface (0c85444dc)
- Reduce struct index tool surface (58ec15e2a)
- Reduce grep tool surface (e3b84ff8f)
- Reduce Vis docs reference text (5a08ade6c)
- Improve terminal media support and editor search (732b4477e)
- Reduce introspection reference docs (b4cbd35a3)
- Reduce MCP reference docs (51bb0ab51)
- Reduce Git reference docs (787301526)
- Reduce shell reference docs (bbe33d429)
- Reduce introspection extension discovery docs (850c5df7c)
- Reduce harness extension discovery docs (a0cf048d8)
- Reduce Git extension discovery docs (d144b5902)
- Reduce shell extension discovery docs (d0f36b2da)
- Reduce MCP extension discovery docs (8adca4ac9)
- Reduce foundation extension discovery docs (1801c2c7a)
- Reduce YAML extension discovery docs (625b6d197)
- Reduce Nippy extension discovery docs (d3748d334)
- Reduce HTTPX extension discovery docs (20e0c5999)
- Reduce requests extension discovery docs (3a6ffc174)
- Reduce urllib3 extension discovery docs (296ae56cc)
- Improve companion, gateway, TUI, and file attributes (930077b92)
- Reduce attachment extension discovery docs (c158b81bc)
- Reduce Ruff extension discovery docs (a5db65cf0)
- Reduce BeautifulSoup extension discovery docs (41482efde)
- Reduce TOML extension discovery docs (a14ffad21)
- Reduce timezone extension discovery docs (0d1a96fa8)
- Reduce pytest extension discovery docs (85d98fc4f)
- Reduce NumPy extension discovery docs (99a9a7149)
- Reduce tabulate extension discovery docs (b5fbfeff4)
- Reduce pandas extension discovery docs (1fc984fe9)
- Reduce FontTools extension discovery docs (eb6df52d6)
- Reduce SQLite extension discovery docs (b3c5e48dd)
- Reduce XlsxWriter extension discovery docs (077db3cea)
- Reduce PPTX extension discovery docs (8ee540d6f)
- Reduce Paramiko extension discovery docs (71561ceae)
- Reduce Matplotlib extension discovery docs (85938d837)
- Reduce Pillow extension discovery docs (efb74cf56)
- Reduce attachment shim discovery docs (2f5d49dc7)
- Reduce SQLite shim discovery docs (1147e2d3c)
- Reduce tabulate shim discovery docs (cd08f0be7)
- Reduce requests shim discovery docs (05071d2fe)
- Reduce BeautifulSoup shim discovery docs (978dfcc80)
- Reduce urllib3 shim discovery docs (ad1177fa5)
- Reduce TOML shim discovery docs (b88814452)
- Reduce PPTX shim discovery docs (be8c505e9)
- Reduce YAML shim discovery docs (7506d5740)
- Reduce timezone shim discovery docs (6f7584ffa)
- Reduce XlsxWriter shim discovery docs (e960ec6b6)
- Reduce pandas shim discovery docs (b695ada80)
- Reduce HTTPX shim discovery docs (5d03f9854)
- Reduce FontTools shim discovery docs (6a9c2f5f4)
- Reduce NumPy shim discovery docs (d2542eaa3)
- Reduce Ruff shim discovery docs (67a1a1a34)
- Reduce PIL shim discovery docs (7689f08fc)
- Reduce Nippy shim discovery docs (3ac70543d)
- Reduce matplotlib shim discovery docs (8c339587b)
- Reduce pytest shim discovery docs (6c189f35e)
- Reduce Paramiko shim discovery docs (c7326ae5d)
- Reduce attachment shim tool docs (53fa235d2)
- Reduce sandbox discovery tool docs (8e0f5ae57)
- Reduce sandbox helper tool docs (29463d297)
- Use FFF for directory listings (6e780f83a)
- Reduce introspection tool surfaces (32fb8690d)
- Reduce skill tool surface (9a949de58)
- Reduce Git tool surface (5c643414c)
- Reduce shell tool surface (e5b2e49a0)
- Reduce language facade tool surfaces (555fcd1b5)
- Reduce node and filesystem tool surfaces (7e410a471)
- Reduce mutation tool surfaces (37c94a04c)
- Reduce read tool surfaces (fb346b800)
- Reduce struct index tool surface (a4ce21b57)
- Reduce session fold tool surface (ca4b5778b)
- refactor(tools): compact engine native contracts (d3473bfb0)
- refactor(tools): compact MCP contracts (995d6ae13)
- refactor(tools): compact repl lifecycle contract (dc89bb6e8)
- fix(companion): make iOS release validation authoritative (a33c57271)
- feat(companion): modernize empty session state (b2643e9d6)
- Improve attachment picker cancellation copy (477eba821)
- refactor(tools): clarify native tool contracts (0348fe903)
- fix(companion): build iOS releases with Xcode 26 (2ef9cf6de)
- fix(companion): install App Store profile in CI (5c05b8615)
- fix(companion): install iOS signing identity in CI (aa2f43133)
- fix(companion): authenticate Xcode archive export (62daa768c)
- fix(companion): scaffold native projects in clean CI (bde4c9cd6)
- refactor: consolidate session introspection (afbe7def0)
- feat(companion): separate application settings (2d44ff13f)
- docs(companion): document beta as the default Play track (f29eafcb9)
- fix(companion): recover Play releases without reuploading (8775b94b3)
- release: update release notes for v0.1.21 (7e838249e)

#### com.blockether/vis-channel-tui
- feat: canonical MCP transports plus video/media attachment support (e2700372f)
- Improve terminal media support and editor search (732b4477e)
- Improve companion, gateway, TUI, and file attributes (930077b92)

#### com.blockether/vis-foundation-bridge
- feat: canonical MCP transports plus video/media attachment support (e2700372f)
- Reduce Bridge tool discovery docs (fcb8313f7)
- Reduce Bridge tool surfaces (a27817463)

#### com.blockether/vis-foundation-search
- Reduce search reference docs (6b2d1c6a9)
- Reduce search extension discovery docs (36040ee03)
- refactor(tools): compact research search contract (64d04a84e)

#### com.blockether/vis-language-clojure
- Reduce Clojure language extension discovery docs (f2e1dc2a2)

#### com.blockether/vis-language-python
- Reduce Python language extension discovery docs (46de06528)

#### com.blockether/vis-language-typescript-bun
- Reduce Bun language extension discovery docs (6d25d2ad5)

## [v0.1.21] - 2026-08-01

### Changed
- docs(companion): release notes for 0.1.21 (2861)
- feat: unify releases and harden live companion behavior
- release: update version files for v0.1.20, bump to next dev version

### Package changes

#### com.blockether/vis
- docs(companion): release notes for 0.1.21 (2861) (51c1fce7d)
- feat: unify releases and harden live companion behavior (52953cd36)
- release: update version files for v0.1.20, bump to next dev version (d6930850e)

#### com.blockether/vis-channel-tui
- feat: unify releases and harden live companion behavior (52953cd36)

## [v0.1.20] - 2026-08-01

### Changed
- chore(deps): svar 0.7.95, refresh the audit inventory
- ci: enforce the locked GraalVM pin across build workflows
- feat: Release viewport performance improvements and accumulated runtime changes
- docs(companion): release notes for 0.1.19 (2854)
- feat(companion): expandable session stats and drafts grouped under their project
- feat(companion): add image viewer and smooth native viewport
- docs(companion): release notes for 0.1.18 (2851)
- perf(companion): keep the app shell off the compositor during keyboard/rotation
- docs(companion): release notes for 0.1.17 (2849)
- style(companion): full-bleed paste blocks in user messages
- perf(companion): update app-shell geometry through CSS custom properties
- docs(companion): release notes for 0.1.16 (2846)
- feat(companion): show recently-active sessions in collapsed projects
- docs(companion): release notes for 0.1.15 (2844)
- perf(companion): isolate shell re-renders from keyboard and rotation frames
- feat(companion): collapsible projects with per-project paging and richer settings
- docs(companion): release notes for 0.1.15 (2841)
- fix(companion): Match composer font sizes and reduce divider thickness
- docs(companion): release notes for 0.1.15 (2839)
- feat(companion): glyph-free composer strip and animated reasoning swap
- docs(companion): release notes for 0.1.15 (2837)
- fix(routing): preserve pinned provider selection
- revert(companion): restore the composer strip glyphs
- revert(companion): bring the glyphs back
- fix(tui): handle whitespace split across styled runs
- docs(companion): release notes for 0.1.15 (2832)
- feat(companion): glyph-free thinking band and model manager
- docs(companion): release notes for 0.1.15 (2830)
- feat(companion): footer reasoning chip, landscape safe areas
- fix(editing): Remove redundant --- before / +++ after labels from diffs
- fix(ci): Restore the last successful native-builder arguments
- fix(ci): give the native builder a 22g heap on the swapfile-backed runner
- fix(ci): switch the preselected ParallelGC off before enabling G1
- fix(ci): Use G1 and an overcommitted heap for the native builder
- docs(companion): release notes for 0.1.15 (2823)
- test(loop): measure the guest-interrupt CPU delta, not JVM-wide CPU
- fix(ci): Limit native-image heap to runner RAM and extend the build timeout
- fix(ci): Increase native-image build heap and support tag rebuilds through workflow dispatch
- docs(audit): refresh dependency inventory
- docs(companion): TestFlight notes for 0.1.14 (2817)
- release: update version files for v0.1.14, bump to next dev version

### Package changes

#### com.blockether/vis
- chore(deps): svar 0.7.95, refresh the audit inventory (e9a1a6f84)
- ci: enforce the locked GraalVM pin across build workflows (0deb9e403)
- feat: Release viewport performance improvements and accumulated runtime changes (66b0c31d8)
- docs(companion): release notes for 0.1.19 (2854) (b0f316183)
- feat(companion): expandable session stats and drafts grouped under their project (da7516494)
- feat(companion): add image viewer and smooth native viewport (91170014c)
- docs(companion): release notes for 0.1.18 (2851) (e43ed8bc6)
- perf(companion): keep the app shell off the compositor during keyboard/rotation (d5f4f08cf)
- docs(companion): release notes for 0.1.17 (2849) (821f28861)
- style(companion): full-bleed paste blocks in user messages (e1e9c7743)
- perf(companion): update app-shell geometry through CSS custom properties (c34efdda8)
- docs(companion): release notes for 0.1.16 (2846) (2815efc72)
- feat(companion): show recently-active sessions in collapsed projects (68352e07b)
- docs(companion): release notes for 0.1.15 (2844) (5b8ddeaa4)
- perf(companion): isolate shell re-renders from keyboard and rotation frames (a70d92516)
- feat(companion): collapsible projects with per-project paging and richer settings (2d04f57a6)
- docs(companion): release notes for 0.1.15 (2841) (49276fdf0)
- fix(companion): Match composer font sizes and reduce divider thickness (d15a8b24b)
- docs(companion): release notes for 0.1.15 (2839) (d0e0b328d)
- feat(companion): glyph-free composer strip and animated reasoning swap (25fa99d8e)
- docs(companion): release notes for 0.1.15 (2837) (bcb1f7cfc)
- fix(routing): preserve pinned provider selection (2add31771)
- revert(companion): restore the composer strip glyphs (cf7f968d4)
- revert(companion): bring the glyphs back (0a8d32b2a)
- docs(companion): release notes for 0.1.15 (2832) (2519dcd7a)
- feat(companion): glyph-free thinking band and model manager (012b26d82)
- docs(companion): release notes for 0.1.15 (2830) (7bd15a8df)
- feat(companion): footer reasoning chip, landscape safe areas (dbab3492c)
- fix(editing): Remove redundant --- before / +++ after labels from diffs (f7870f43b)
- fix(ci): Restore the last successful native-builder arguments (8edf48275)
- fix(ci): give the native builder a 22g heap on the swapfile-backed runner (fff80c57a)
- fix(ci): switch the preselected ParallelGC off before enabling G1 (e63b9282a)
- fix(ci): Use G1 and an overcommitted heap for the native builder (8ea6b9d15)
- docs(companion): release notes for 0.1.15 (2823) (c85f7da50)
- test(loop): measure the guest-interrupt CPU delta, not JVM-wide CPU (2626ea8d7)
- fix(ci): Limit native-image heap to runner RAM and extend the build timeout (715cd41e2)
- fix(ci): Increase native-image build heap and support tag rebuilds through workflow dispatch (eadda4851)
- docs(audit): refresh dependency inventory (8e2a282f3)
- docs(companion): TestFlight notes for 0.1.14 (2817) (0738c1822)
- release: update version files for v0.1.14, bump to next dev version (34f89e45b)

#### com.blockether/vis-channel-tui
- feat: Release viewport performance improvements and accumulated runtime changes (66b0c31d8)
- fix(tui): handle whitespace split across styled runs (cdf9bd256)

#### com.blockether/vis-persistance-sqlite
- feat: Release viewport performance improvements and accumulated runtime changes (66b0c31d8)

## [v0.1.14] - 2026-07-30

### Changed
- fix(editing): Preserve newlines in structural edits and support comment documentation across 28 languages
- Record the 0.1.14 (2815) release notes
- Cover turn attachments with tests and note 0.1.14 in the changelog
- Bump tree-sitter-language-pack to 1.12.3-blockether.32
- Serve a turn's inline attachments and hide the footer mid-turn
- Bump tree-sitter-language-pack to 1.12.3-blockether.31
- Name every working directory `cwd` across the tool surface
- Cache live turn content for immediate rendering on session re-entry
- docs(companion): release notes for 0.1.14 (2808)
- Let the companion app change the reasoning mode
- Adopt already-running turns in the companion session screen
- Add PRIVACY.md for the companion app (Play store policy URL)
- Ensure turns emit terminal events and bound Python GC
- Allow block-local shadowing of bound tool names in vis Python
- docs(companion): release notes for 0.1.14 (2802)
- Unify tool input carriers and refresh companion diff view
- Fix gateway, Python, Git, and TUI regressions (#61, #73, #74, #75)
- Fix failed turn error cards after watchdog recovery
- Guard orphan retirement against registered gateways
- Retire orphaned loopback gateways before restart
- Route extension subprocess APIs through jailed shell
- Improve dotenv environment handling
- Activate Git tool for nested repositories
- feat(git): gate commits through verification hooks
- docs(bridge): Prefer JSON in Bridge extension docs
- fix: enforce GraalVM pin consistency
- chore: update GraalVM and extension runtime
- Smooth terminal result scrolling
- Improve extension configuration and tools
- Refresh shell bindings after settings changes
- Respect disabled shell toggle in sub-agents
- Restore transcript layout stabilization
- Limit NTR browsing to latest turn
- Simplify companion reconnect and transcript behavior
- Improve compaction guidance and retry diagnostics
- feat(build): install the pinned GraalVM CE automatically when it is missing
- fix(companion): stabilize transcript rotation
- refactor(prompt,fold): Clarify instructions and advertise only the five newest NTR entries
- fix(provider-error): Attribute injected tool fields to the gateway rather than a Vis schema
- feat(titling): Generate LLM titles after turns through a separate route
- test(loop): the deferred title upgrade is after-turn-auto-title! (#71)
- feat(titling): configurable session titling, deferred past the foreground turn (#71)
- test(loop): widen the observation-batch concurrency margin for loaded runners
- test(tui): de-flake the live-progress layout budget on shared runners
- chore(audit): regenerate audit/README.md for svar 0.7.88
- fix(cli): describe vis as a coding agent, not a "Recursive Language Model"
- feat(config): per-provider `is_stateless` for gateways that reject replayed item ids
- release: update version files for v0.1.13, bump to next dev version
- chore(audit): regenerate the dependency inventory (ruff 0.3.2, svar 0.7.86)

### Package changes

#### com.blockether/vis
- fix(editing): Preserve newlines in structural edits and support comment documentation across 28 languages (edcac200a)
- Record the 0.1.14 (2815) release notes (e50c94af9)
- Cover turn attachments with tests and note 0.1.14 in the changelog (060fe81df)
- Bump tree-sitter-language-pack to 1.12.3-blockether.32 (e3b729f13)
- Serve a turn's inline attachments and hide the footer mid-turn (29a05339a)
- Bump tree-sitter-language-pack to 1.12.3-blockether.31 (f6881c9dd)
- Name every working directory `cwd` across the tool surface (4df25f19e)
- Cache live turn content for immediate rendering on session re-entry (ece994fa2)
- docs(companion): release notes for 0.1.14 (2808) (96563d153)
- Let the companion app change the reasoning mode (f567648ee)
- Adopt already-running turns in the companion session screen (2dd3ad3ba)
- Add PRIVACY.md for the companion app (Play store policy URL) (4ea71f8a3)
- Ensure turns emit terminal events and bound Python GC (5bb959dd7)
- Allow block-local shadowing of bound tool names in vis Python (88bbea7eb)
- docs(companion): release notes for 0.1.14 (2802) (971591d06)
- Unify tool input carriers and refresh companion diff view (7e3b8a2c2)
- Fix gateway, Python, Git, and TUI regressions (#61, #73, #74, #75) (571e761d4)
- Fix failed turn error cards after watchdog recovery (c9b84ab7e)
- Guard orphan retirement against registered gateways (21cb13822)
- Retire orphaned loopback gateways before restart (bc49a4636)
- Route extension subprocess APIs through jailed shell (17808cf25)
- Improve dotenv environment handling (f9202278d)
- Activate Git tool for nested repositories (028fcce96)
- feat(git): gate commits through verification hooks (826c528c5)
- fix: enforce GraalVM pin consistency (dfece5942)
- chore: update GraalVM and extension runtime (fe6d2949a)
- Smooth terminal result scrolling (56568baa0)
- Improve extension configuration and tools (31a974b4b)
- Refresh shell bindings after settings changes (eef369280)
- Respect disabled shell toggle in sub-agents (a3ff72111)
- Restore transcript layout stabilization (66da8bf72)
- Limit NTR browsing to latest turn (ce8f20afa)
- Simplify companion reconnect and transcript behavior (bf8988086)
- Improve compaction guidance and retry diagnostics (c39edc0b8)
- feat(build): install the pinned GraalVM CE automatically when it is missing (956cb66aa)
- fix(companion): stabilize transcript rotation (636ea5af0)
- refactor(prompt,fold): Clarify instructions and advertise only the five newest NTR entries (df93fefef)
- fix(provider-error): Attribute injected tool fields to the gateway rather than a Vis schema (7abfd121a)
- feat(titling): Generate LLM titles after turns through a separate route (a696d8d2d)
- test(loop): the deferred title upgrade is after-turn-auto-title! (#71) (ec1c01f38)
- feat(titling): configurable session titling, deferred past the foreground turn (#71) (eb0b6a793)
- test(loop): widen the observation-batch concurrency margin for loaded runners (3f1fe723c)
- chore(audit): regenerate audit/README.md for svar 0.7.88 (dbe920b6b)
- fix(cli): describe vis as a coding agent, not a "Recursive Language Model" (0e737768d)
- feat(config): per-provider `is_stateless` for gateways that reject replayed item ids (41f87ea34)
- release: update version files for v0.1.13, bump to next dev version (2a35e648b)
- chore(audit): regenerate the dependency inventory (ruff 0.3.2, svar 0.7.86) (af62949a3)

#### com.blockether/vis-channel-tui
- Cache live turn content for immediate rendering on session re-entry (ece994fa2)
- Allow block-local shadowing of bound tool names in vis Python (88bbea7eb)
- Unify tool input carriers and refresh companion diff view (7e3b8a2c2)
- Fix gateway, Python, Git, and TUI regressions (#61, #73, #74, #75) (571e761d4)
- Fix failed turn error cards after watchdog recovery (c9b84ab7e)
- feat(git): gate commits through verification hooks (826c528c5)
- chore: update GraalVM and extension runtime (fe6d2949a)
- Smooth terminal result scrolling (56568baa0)
- Improve extension configuration and tools (31a974b4b)
- Improve compaction guidance and retry diagnostics (c39edc0b8)
- test(tui): de-flake the live-progress layout budget on shared runners (ca49b15e0)

#### com.blockether/vis-foundation-bridge
- feat(git): gate commits through verification hooks (826c528c5)
- docs(bridge): Prefer JSON in Bridge extension docs (f8e973098)

#### com.blockether/vis-foundation-search
- Cache live turn content for immediate rendering on session re-entry (ece994fa2)
- Improve extension configuration and tools (31a974b4b)

#### com.blockether/vis-foundation-voice
- Cache live turn content for immediate rendering on session re-entry (ece994fa2)

#### com.blockether/vis-language-clojure
- Name every working directory `cwd` across the tool surface (4df25f19e)
- Cache live turn content for immediate rendering on session re-entry (ece994fa2)
- Unify tool input carriers and refresh companion diff view (7e3b8a2c2)

#### com.blockether/vis-language-python
- Name every working directory `cwd` across the tool surface (4df25f19e)
- Cache live turn content for immediate rendering on session re-entry (ece994fa2)
- Unify tool input carriers and refresh companion diff view (7e3b8a2c2)

#### com.blockether/vis-language-typescript-bun
- Name every working directory `cwd` across the tool surface (4df25f19e)
- Cache live turn content for immediate rendering on session re-entry (ece994fa2)

#### com.blockether/vis-persistance-sqlite
- Unify tool input carriers and refresh companion diff view (7e3b8a2c2)
- chore: update GraalVM and extension runtime (fe6d2949a)
- Limit NTR browsing to latest turn (ce8f20afa)

### Added

- Bridge exact-candidate options in `br/check` and `br/run-evidence`.
- Add a shared fail-closed :git/commit operation for the Git tool and TUI Magit. Resolve repository options, reject index-changing commit forms, recheck staged content and verify the resulting tree. Bridge supplies the lifecycle approval hook.

### Changed

- `vis-foundation-bridge` now targets the Bridge 0.2.2
  candidate-verification API.
- tree-sitter-language-pack 1.12.3-blockether.34 preserves final newlines and CRLF endings across structural edits and replaces only non-whitespace node content. Support add_doc/replace_doc for 26 languages that use comment documentation.

### Fixed

- `struct_patch` moves no longer drop the file's trailing newline (or `\r`):
  the structural editor now splits lines without collapsing the final empty
  line, and only collapses a seam when there is one.

## [v0.1.13] - 2026-07-29

### Changed
- chore(deps): svar 0.7.86 treats exhausted quota, credit and budget as non-retryable errors
- feat(companion): collapse recorded non-image attachments into one disclosure row
- feat(python): read packaging metadata with Python's own parsers, add `python.source_paths`
- fix(companion): a dead event stream can no longer silently freeze an open session
- feat(python): ruff config discovery, `vis python -m ruff`, formatted shims
- feat(python): ruff-powered format_code/lint_code for the Python pack
- feat(python): infer more src-layout import roots for vis python (#62)
- fix(sandbox): stop losing the real Python error on warm contexts
- fix(gateway): avoid holding the state lock across session work
- feat(companion): expire superseded TestFlight builds
- fix(sandbox): always grant the ~/.vis session folder in the engine
- feat(introspection): gate session self-inspection behind a toggle
- docs(companion): TestFlight notes for 0.1.13 (2755)
- feat(provider-error): classify a too-small output-token budget
- fix(reload): re-hydrate feature toggles from config on /reload
- refactor(tools): always respect .gitignore; config-only filesystem + search scope
- docs(companion): TestFlight notes for 0.1.13 (2751)
- feat: add a web-search toggle, typed extension schemas and accurate Python CLI exit codes
- refactor(tools): use ranges-only line windows
- test(shims): cover deferred shim dependency loading
- test(loop): tolerate runner JIT activity after timeout
- docs(audit): refresh generated dependency audit
- fix(ci): size macOS heap for Truffle suite
- test(jail): align contract with supported runtime
- fix(ci): probe Linux jail capability before E2E
- fix(audit): generate inventory date in UTC
- fix(ci): prepare generated Android project before Gradle
- docs(audit): refresh dependency inventory
- docs(companion): TestFlight notes for 0.1.13 (2739)
- fix(python): link extension shims statically
- docs(companion): TestFlight notes for 0.1.13 (2737)
- fix(native): arm AWT headless at runtime, not at image-build time
- build(companion): one version everywhere, from the repo-root VERSION
- feat(queue): cancelled turn returns queued messages to the input
- shims: move every sandbox shim's Python into real .py resources
- companion: release notes for 1.0.1 (2732)
- attachments: drop image optimization, keep container conversion only
- providers: add OpenRouter and persist auth files in snake_case
- release: notes for 1.0.1 (2729)
- companion: native iOS viewport bridge for rotation and resume
- cli: make `vis update` explain and recover from diverged history (#53)
- companion: clamp the shell to the device when iOS resumes an oversized webview
- release: notes for 1.0.1 (2725)
- companion cold-open cache, justified fold cards, config-driven model pick
- release: notes for 1.0.1 (2723)
- companion: kill rotation layout thrash, restore justified prose
- release: notes for 1.0.1 (2721)
- companion: request/transcription deadlines, durable voice outbox, rotation + typography fixes
- fix(shell): allow host-root descendants outside jail
- companion: coalesced tool-card grids, justified prose, correct live ticker
- release: notes for 1.0.1 (2717)
- companion: Companion: accurate live status, coordinated keyboard movement and resume at the end
- companion: one-motion iOS keyboard; TUI limits, shims, editing fixes
- labelled ntr recovery, image optimization at ingest, companion back/paste/perf
- release: update version files for v0.1.12, bump to next dev version

### Package changes

#### com.blockether/vis
- chore(deps): svar 0.7.86 treats exhausted quota, credit and budget as non-retryable errors (02252578e)
- feat(companion): collapse recorded non-image attachments into one disclosure row (9dba6166e)
- feat(python): read packaging metadata with Python's own parsers, add `python.source_paths` (f8ac1d4ec)
- fix(companion): a dead event stream can no longer silently freeze an open session (c229e28d5)
- feat(python): ruff config discovery, `vis python -m ruff`, formatted shims (83082fdb9)
- feat(python): ruff-powered format_code/lint_code for the Python pack (99352e9a6)
- feat(python): infer more src-layout import roots for vis python (#62) (8a0a4751d)
- fix(sandbox): stop losing the real Python error on warm contexts (655a6586d)
- fix(gateway): avoid holding the state lock across session work (3b4363478)
- feat(companion): expire superseded TestFlight builds (922f6ca97)
- fix(sandbox): always grant the ~/.vis session folder in the engine (edbdb1375)
- feat(introspection): gate session self-inspection behind a toggle (38db934ae)
- docs(companion): TestFlight notes for 0.1.13 (2755) (db43ca288)
- feat(provider-error): classify a too-small output-token budget (8f20677e1)
- fix(reload): re-hydrate feature toggles from config on /reload (75893813a)
- refactor(tools): always respect .gitignore; config-only filesystem + search scope (6f89aaa01)
- docs(companion): TestFlight notes for 0.1.13 (2751) (4966f3233)
- feat: add a web-search toggle, typed extension schemas and accurate Python CLI exit codes (a9ee2d552)
- refactor(tools): use ranges-only line windows (136c408dd)
- test(shims): cover deferred shim dependency loading (df5a6b7c1)
- test(loop): tolerate runner JIT activity after timeout (522367ffa)
- docs(audit): refresh generated dependency audit (a68962e34)
- fix(ci): size macOS heap for Truffle suite (e0da867db)
- test(jail): align contract with supported runtime (7218a90c2)
- fix(ci): probe Linux jail capability before E2E (2df6f1102)
- fix(audit): generate inventory date in UTC (3d53adf52)
- fix(ci): prepare generated Android project before Gradle (69bfc6842)
- docs(audit): refresh dependency inventory (42a8c63e4)
- docs(companion): TestFlight notes for 0.1.13 (2739) (98d98e7b3)
- fix(python): link extension shims statically (5d7cf4c0a)
- docs(companion): TestFlight notes for 0.1.13 (2737) (606941f36)
- fix(native): arm AWT headless at runtime, not at image-build time (8bcec2f9d)
- build(companion): one version everywhere, from the repo-root VERSION (6fc89832e)
- feat(queue): cancelled turn returns queued messages to the input (505bb13d8)
- shims: move every sandbox shim's Python into real .py resources (ce39c555b)
- companion: release notes for 1.0.1 (2732) (cbe597b9d)
- attachments: drop image optimization, keep container conversion only (b8e0e9875)
- providers: add OpenRouter and persist auth files in snake_case (3ee3993c6)
- release: notes for 1.0.1 (2729) (a1152ddff)
- companion: native iOS viewport bridge for rotation and resume (ffdb768f5)
- cli: make `vis update` explain and recover from diverged history (#53) (f369fdaed)
- companion: clamp the shell to the device when iOS resumes an oversized webview (1b7da420f)
- release: notes for 1.0.1 (2725) (2bc67ac68)
- companion cold-open cache, justified fold cards, config-driven model pick (80f263b81)
- release: notes for 1.0.1 (2723) (1911c5883)
- companion: kill rotation layout thrash, restore justified prose (d9c943e47)
- release: notes for 1.0.1 (2721) (5340873cd)
- companion: request/transcription deadlines, durable voice outbox, rotation + typography fixes (f11835f3f)
- fix(shell): allow host-root descendants outside jail (e226f48d2)
- companion: coalesced tool-card grids, justified prose, correct live ticker (d8bd17eb2)
- release: notes for 1.0.1 (2717) (406756439)
- companion: Companion: accurate live status, coordinated keyboard movement and resume at the end (445a3b2d4)
- companion: one-motion iOS keyboard; TUI limits, shims, editing fixes (154a0e343)
- labelled ntr recovery, image optimization at ingest, companion back/paste/perf (f6a109f89)
- release: update version files for v0.1.12, bump to next dev version (f07ee491c)

#### com.blockether/vis-channel-tui
- refactor(tools): always respect .gitignore; config-only filesystem + search scope (6f89aaa01)
- feat(queue): cancelled turn returns queued messages to the input (505bb13d8)
- attachments: drop image optimization, keep container conversion only (b8e0e9875)
- companion cold-open cache, justified fold cards, config-driven model pick (80f263b81)
- companion: one-motion iOS keyboard; TUI limits, shims, editing fixes (154a0e343)

#### com.blockether/vis-foundation-search
- feat: add a web-search toggle, typed extension schemas and accurate Python CLI exit codes (a9ee2d552)

#### com.blockether/vis-language-clojure
- feat(queue): cancelled turn returns queued messages to the input (505bb13d8)

#### com.blockether/vis-language-python
- feat(python): ruff config discovery, `vis python -m ruff`, formatted shims (83082fdb9)
- feat(python): ruff-powered format_code/lint_code for the Python pack (99352e9a6)

#### com.blockether/vis-persistance-sqlite
- refactor(tools): always respect .gitignore; config-only filesystem + search scope (6f89aaa01)
- companion: request/transcription deadlines, durable voice outbox, rotation + typography fixes (f11835f3f)
- labelled ntr recovery, image optimization at ingest, companion back/paste/perf (f6a109f89)

#### com.blockether/vis-provider-anthropic
- providers: add OpenRouter and persist auth files in snake_case (3ee3993c6)

#### com.blockether/vis-provider-github-copilot
- providers: add OpenRouter and persist auth files in snake_case (3ee3993c6)
- companion: one-motion iOS keyboard; TUI limits, shims, editing fixes (154a0e343)
- labelled ntr recovery, image optimization at ingest, companion back/paste/perf (f6a109f89)

#### com.blockether/vis-provider-openai-codex
- providers: add OpenRouter and persist auth files in snake_case (3ee3993c6)

#### com.blockether/vis-provider-openrouter
- providers: add OpenRouter and persist auth files in snake_case (3ee3993c6)

#### com.blockether/vis-provider-zai
- providers: add OpenRouter and persist auth files in snake_case (3ee3993c6)

## [v0.1.12] - 2026-07-28

### Changed
- feat(config): provider `compatibility` key, svar model limits, vis.yml model order
- turn failures: fail once, fail legibly; session_fold kwargs; repo-wide format
- session_fold: accept keyword arguments from the Python sandbox
- config: name the failing fields and stop dumping a stack trace
- gateway state test: verify over-budget turns are retained rather than deferred
- release notes: keep one preamble in CHANGELOG.md, human-readable 2707 entry
- Restore images on transcript reload, smooth rotation, auto TestFlight notes
- shell logs: return the tail once as plain strings
- docs(language-surface): note lint_code also reports reflection + boxed-math
- Lint clean, dependency refresh, repo-wide format and top-level spacing pass
- Tailscale address preference, persisted draft messages, rotation-aware viewport, shell send keystroke labels, nippy shim merge
- fix(companion,gateway): resume/keyboard/scroll fixes, unread marks, swipe actions
- fix(tui): preserve terminal cancellation notice
- fix(bridge): unblock nested workspace searches
- feat(bridge): discover projects across workspace sessions
- refactor(bridge): remove redundant next surface
- Native QR scanning on iOS, wider pairing bind, companion fixes
- feat(gateway,companion): self-configuring pairing, loopback mirror, and answer-bearing push
- release: update version files for v0.1.11, bump to next dev version

### Package changes

#### com.blockether/vis
- feat(config): provider `compatibility` key, svar model limits, vis.yml model order (1c2478678)
- turn failures: fail once, fail legibly; session_fold kwargs; repo-wide format (18cadf1f9)
- session_fold: accept keyword arguments from the Python sandbox (1fbad6b56)
- config: name the failing fields and stop dumping a stack trace (5d270615b)
- gateway state test: verify over-budget turns are retained rather than deferred (d361085f1)
- release notes: keep one preamble in CHANGELOG.md, human-readable 2707 entry (3df9a77cb)
- Restore images on transcript reload, smooth rotation, auto TestFlight notes (16c287e2e)
- shell logs: return the tail once as plain strings (9c94b083a)
- docs(language-surface): note lint_code also reports reflection + boxed-math (27e66a4ba)
- Lint clean, dependency refresh, repo-wide format and top-level spacing pass (947e61281)
- Tailscale address preference, persisted draft messages, rotation-aware viewport, shell send keystroke labels, nippy shim merge (89ffa1761)
- fix(companion,gateway): resume/keyboard/scroll fixes, unread marks, swipe actions (c8cface3a)
- fix(bridge): unblock nested workspace searches (64637a76c)
- feat(bridge): discover projects across workspace sessions (4e4560352)
- Native QR scanning on iOS, wider pairing bind, companion fixes (e710ee571)
- feat(gateway,companion): self-configuring pairing, loopback mirror, and answer-bearing push (12be0911e)
- release: update version files for v0.1.11, bump to next dev version (53c36bbf4)

#### com.blockether/vis-channel-tui
- turn failures: fail once, fail legibly; session_fold kwargs; repo-wide format (18cadf1f9)
- session_fold: accept keyword arguments from the Python sandbox (1fbad6b56)
- config: name the failing fields and stop dumping a stack trace (5d270615b)
- Restore images on transcript reload, smooth rotation, auto TestFlight notes (16c287e2e)
- Lint clean, dependency refresh, repo-wide format and top-level spacing pass (947e61281)
- Tailscale address preference, persisted draft messages, rotation-aware viewport, shell send keystroke labels, nippy shim merge (89ffa1761)
- fix(companion,gateway): resume/keyboard/scroll fixes, unread marks, swipe actions (c8cface3a)
- fix(tui): preserve terminal cancellation notice (8a25d5e84)
- feat(bridge): discover projects across workspace sessions (4e4560352)
- Native QR scanning on iOS, wider pairing bind, companion fixes (e710ee571)
- feat(gateway,companion): self-configuring pairing, loopback mirror, and answer-bearing push (12be0911e)

#### com.blockether/vis-foundation-bridge
- turn failures: fail once, fail legibly; session_fold kwargs; repo-wide format (18cadf1f9)
- Lint clean, dependency refresh, repo-wide format and top-level spacing pass (947e61281)
- fix(bridge): unblock nested workspace searches (64637a76c)
- feat(bridge): discover projects across workspace sessions (4e4560352)
- refactor(bridge): remove redundant next surface (102d26a1f)

#### com.blockether/vis-foundation-search
- Lint clean, dependency refresh, repo-wide format and top-level spacing pass (947e61281)

#### com.blockether/vis-foundation-voice
- turn failures: fail once, fail legibly; session_fold kwargs; repo-wide format (18cadf1f9)
- config: name the failing fields and stop dumping a stack trace (5d270615b)
- Lint clean, dependency refresh, repo-wide format and top-level spacing pass (947e61281)
- Tailscale address preference, persisted draft messages, rotation-aware viewport, shell send keystroke labels, nippy shim merge (89ffa1761)

#### com.blockether/vis-language-clojure
- Lint clean, dependency refresh, repo-wide format and top-level spacing pass (947e61281)

#### com.blockether/vis-language-python
- turn failures: fail once, fail legibly; session_fold kwargs; repo-wide format (18cadf1f9)

#### com.blockether/vis-language-typescript-bun
- turn failures: fail once, fail legibly; session_fold kwargs; repo-wide format (18cadf1f9)

#### com.blockether/vis-persistance-sqlite
- turn failures: fail once, fail legibly; session_fold kwargs; repo-wide format (18cadf1f9)
- config: name the failing fields and stop dumping a stack trace (5d270615b)
- Restore images on transcript reload, smooth rotation, auto TestFlight notes (16c287e2e)
- Lint clean, dependency refresh, repo-wide format and top-level spacing pass (947e61281)
- Tailscale address preference, persisted draft messages, rotation-aware viewport, shell send keystroke labels, nippy shim merge (89ffa1761)

#### com.blockether/vis-provider-anthropic
- Lint clean, dependency refresh, repo-wide format and top-level spacing pass (947e61281)

#### com.blockether/vis-provider-github-copilot
- Lint clean, dependency refresh, repo-wide format and top-level spacing pass (947e61281)

#### com.blockether/vis-provider-openai-codex
- Lint clean, dependency refresh, repo-wide format and top-level spacing pass (947e61281)

#### com.blockether/vis-provider-zai
- Lint clean, dependency refresh, repo-wide format and top-level spacing pass (947e61281)

### Changed
- feat(workspace): move `/draft-blank` under the draft tree as `/draft blank <label>`

## [v0.1.11] - 2026-07-27

### Changed
- fix(native): give the arm64 builder the heap it measurably needs
- feat(gateway): protocol version handshake + compatibility verdict
- feat(config,ui): ${VAR} config references, provider-level env gaps, drop "gateway" from user-facing copy
- eval: Improve senior SWE bench reporting
- feat(tui): dissolve the transcript in when a session opens
- release: update version files for v0.1.10, bump to next dev version

### Package changes

#### com.blockether/vis
- fix(native): give the arm64 builder the heap it measurably needs (5f973b184)
- feat(gateway): protocol version handshake + compatibility verdict (ea2226448)
- feat(config,ui): ${VAR} config references, provider-level env gaps, drop "gateway" from user-facing copy (796c917ad)
- eval: Improve senior SWE bench reporting (4743d9263)
- release: update version files for v0.1.10, bump to next dev version (10c022eef)

#### com.blockether/vis-channel-tui
- feat(gateway): protocol version handshake + compatibility verdict (ea2226448)
- feat(config,ui): ${VAR} config references, provider-level env gaps, drop "gateway" from user-facing copy (796c917ad)
- feat(tui): dissolve the transcript in when a session opens (708e19504)

## [v0.1.10] - 2026-07-27

### Changed
- fix(native): release Linux x64 and arm64 binaries from CI and remove the unsupported macOS job
- release: update version files for v0.1.9, bump to next dev version

### Package changes

#### com.blockether/vis
- fix(native): release Linux x64 and arm64 binaries from CI and remove the unsupported macOS job (005b9b806)
- release: update version files for v0.1.9, bump to next dev version (d00e41718)

## [v0.1.9] - 2026-07-27

### Changed
- fix(native): build macOS on the 14 GB Intel runner, delete stale target/vis
- feat(companion): header-first python card and live transcript entrance
- fix(loop): price fold weights from the visible wire projection
- fix(shell): normalize captured terminal output before fencing
- fix(tui): make the code-band accordion reachable and header-first
- release: update version files for v0.1.8, bump to next dev version

### Package changes

#### com.blockether/vis
- fix(native): build macOS on the 14 GB Intel runner, delete stale target/vis (9883cb0c4)
- feat(companion): header-first python card and live transcript entrance (b9263165f)
- fix(loop): price fold weights from the visible wire projection (c4aa24331)
- fix(shell): normalize captured terminal output before fencing (a386197d2)
- release: update version files for v0.1.8, bump to next dev version (44518611d)

#### com.blockether/vis-channel-tui
- fix(tui): make the code-band accordion reachable and header-first (928ab62ea)

## [v0.1.8] - 2026-07-27

### Changed
- ci(native): restore workflow, community-only, macOS quick-build (-Ob)
- feat: improve companion pairing and context rendering
- feat(copilot): use svar 0.7.84 current models
- Improve transcript previews and runtime reliability
- build(native): drop the corporate profile — community-only distributions
- release: update version files for v0.1.7, bump to next dev version

### Package changes

#### com.blockether/vis
- ci(native): restore workflow, community-only, macOS quick-build (-Ob) (7d19345a3)
- feat: improve companion pairing and context rendering (43c935dba)
- feat(copilot): use svar 0.7.84 current models (3fc447867)
- Improve transcript previews and runtime reliability (5162cee30)
- build(native): drop the corporate profile — community-only distributions (02767a32e)
- release: update version files for v0.1.7, bump to next dev version (135117911)

#### com.blockether/vis-channel-tui
- feat: improve companion pairing and context rendering (43c935dba)
- Improve transcript previews and runtime reliability (5162cee30)

#### com.blockether/vis-language-clojure
- Improve transcript previews and runtime reliability (5162cee30)

#### com.blockether/vis-persistance-sqlite
- Improve transcript previews and runtime reliability (5162cee30)

#### com.blockether/vis-provider-github-copilot
- feat(copilot): use svar 0.7.84 current models (3fc447867)
- Improve transcript previews and runtime reliability (5162cee30)

## [v0.1.7] - 2026-07-27

### Changed
- ci: provision swap for corporate native image
- release: update version files for v0.1.6, bump to next dev version

### Package changes

#### com.blockether/vis
- ci: provision swap for corporate native image (2bdc2096a)
- release: update version files for v0.1.6, bump to next dev version (f977db0da)

## [v0.1.6] - 2026-07-27

### Changed
- fix(native): bound GraalPy analysis memory
- Harden prompts, persistence, and mobile push delivery
- Improve compaction persistence and agent guidance
- fix(persistence): restore canonical assistant blocks
- release: update version files for v0.1.5, bump to next dev version

### Package changes

#### com.blockether/vis
- fix(native): bound GraalPy analysis memory (1a55017b7)
- Harden prompts, persistence, and mobile push delivery (20f149d89)
- Improve compaction persistence and agent guidance (a5da90763)
- fix(persistence): restore canonical assistant blocks (8e2e145b1)
- release: update version files for v0.1.5, bump to next dev version (4316b08de)

#### com.blockether/vis-persistance-sqlite
- Improve compaction persistence and agent guidance (a5da90763)
- fix(persistence): restore canonical assistant blocks (8e2e145b1)

## [v0.1.5] - 2026-07-26

### Changed
- feat: harden context handling and push notifications
- fix(runtime): rescue provider auth failures
- fix(companion): prepare manual iOS archives
- fix(loop): let repeated actions continue
- feat(companion): automate TestFlight releases
- fix: harden gateway compatibility and runtime lifecycle
- fix(gateway): validate transcript window parameters
- feat: page companion transcripts and clarify shell calls
- fix: streamline queued polling and session surfaces
- test: synchronize interrupted gather child
- fix: harden session recovery and provider surfaces
- fix(ci): restore local provider presets
- fix(tui): keep navigator scroll arithmetic primitive
- feat: harden queues, tools, and companion
- fix(gateway): refresh stall watchdog on real progress
- companion: canonical type scale, line-height in the scale, taller session header
- perf(search): delegate all ignore rules to fff and remove the Clojure filesystem walk
- fix(queue): images in queued turns render as chips, not raw paths
- fix(companion): smaller composer text and narrower +/mic buttons on phone
- fix(companion): center the model caption below the composer and add spacing from the screen edge
- perf(companion): cache /v1/router for 5 minutes and prefetch it at connect
- fix(companion): New session back to solid primary; Share chip primary
- fix(companion): model badge spans the composer width
- fix(companion): model badge centered below the composer box, smaller
- fix(companion): smaller Button chrome; sessions header actions share one palette
- fix(companion): shrink session header chrome; move model picker under the composer as a badge
- fix(companion): shrink composer + chrome — 36px icon buttons, smaller input text, 12px base
- style(companion): bold button labels, smaller buttons and input text
- fix(companion): point Capacitor ios.scheme at the real Xcode scheme
- feat(providers): per-gateway providers, gateway-side auth, and session model pinning
- perf(search): canonical pooled-fff search path
- fix(lint): clear every eslint + clj-kondo finding
- feat(tui): flatten dialog, footer, and button chrome onto terminal background
- Show authenticated OAuth providers in Router/Models manager
- deps: bump svar to 0.7.77 (claude-opus-5)
- Upstream vis config
- Move network egress config under jail.network, gated by jail.enabled
- Fix fold-card savings note breaking intent recording; type levels param
- Fold card always reports savings, even a no-op re-fold
- chore: sync working tree
- fix(companion): point session search client at /v1/sessions/actions/search
- fix(sandbox): align config-spec test + docs to jail.enabled rename (off by default)
- Session search: title-first transcript preview across TUI and Companion
- Group GitHub Copilot tiers and filter to active variant (#47, #48)
- chore: working-tree updates (companion screens, copilot provider)
- Merge remote-tracking branch 'origin/main'
- Normalize toggle values to strings; surface config-denial hint in access view
- chore(tui): channel-tui dialog/test updates
- chore(deps): bump tree-sitter-language-pack to 1.12.3-blockether.23
- vis-companion: TS7-compatible capacitor config codegen + build:ios
- chore(sandbox): sandbox off by default; config-spec rooted paths + deny-exec + ports; net-probe; docs + repo-wide reformat
- Fix lint warning in oauth_test and stage pending workspace changes
- Fixes
- feat(providers): surface & route authenticated OAuth providers; bound gather pool
- Suggest Tailscale IP when pairing a loopback-bound gateway
- feat(streaming): distinct native-call preview phase + svar 0.7.75
- fix(streaming): render native tool previews distinctly
- fix(tui): scope Codex verbosity to session provider
- chore(deps): bump tree-sitter-language-pack .20 -> .21 (TSX value bindings + arities)
- chore(deps): bump tree-sitter-language-pack to 1.12.3-blockether.20
- feat(editing): struct_index range/ranges windows + resilient edit-kind resolution
- feat(editing): fold rg into find_files (name+content search); assorted WIP
- feat(sandbox): per-session Seatbelt jail + gateway MITM egress proxy
- chore(deps): bump svar to 0.7.73 (health-gated connect-blip retry)
- chore: remove committed transcript scratch artifacts
- Fix ForeignObject leak in session_state transcript projection
- feat(transcript): canonical /export dialog with gateway md+html routes
- feat(transcript): surface python stdout and attachments in transcript (#40)
- fix(env-python): make tool failures catchable in-block (#42)
- Fix Blockether light theme tab colors and dialog margins
- fix(paramiko): drop shared MINA SSHD io-factory so every server negotiates
- Render fixes
- fix(channel-tui): restore result-row copy alignment for pre-indented output
- fix(paramiko-shim): self-reap MINA sshd host-side on session close
- fix(gateway/bus): treat turn.cancelled as terminal in hydrate!
- fix(channel-tui): declare flatland/ordered dep + align queue-close test
- fix(prompt): gate user-pasted images on model vision + steer PIL fallback
- deps: bump com.blockether/bridge 0.1.2 -> 0.2.1
- Fix cat tool to accept all-kwargs spec map with path key
- fix(editing): steer append_child/prepend_child used with a NAME locator
- fix: preserve summary-only printed results
- deps: bump svar 0.7.69 -> 0.7.70 (transient-message classifier: statusless/wrapper/gRPC transients + mid-stream code casing)
- fix(tui): Linux clipboard OSC 52 fallback + scroll-safe transcript copy
- Remove Piper TTS (speaking) from voice extension
- Fix the errors
- wip: in-progress vis changes
- chore(deps): bump com.blockether/svar 0.7.66 -> 0.7.67 (catalog-driven Copilot vision)
- chore(deps): bump com.blockether/svar 0.7.65 -> 0.7.66
- Optimizations
- Render doc/apropos native cards as authored markdown
- refactor(lint): drop redundant coercions; suppress clj-kondo false positives
- style: blank line between all top-level forms
- feat(clojure-format): report which backend formatted each result
- style: full-project cljfmt reformat
- fix(tui-magit): make status keybindings faithful to vanilla magit
- fix(clojure-test): relativize fault file paths in repl-mode test output
- fix(python-cli): wire caller stdin into CLI context so -c/FILE can read sys.stdin
- fix(self-docs): vis_docs both arities return {"pages": [...]} shape
- Fixes to anchored editing
- fix(provider): name rejected tool schemas
- fix(tools): reject nonportable schema roots
- fix(prompt): enforce compact actionable style
- perf(tui): drop lazy-mapcat counter atom in list->lines; StringBuilder CLI lists
- docs(extensions): prefer native agent tools
- perf(render): drop per-list counter atoms for pure map-indexed
- test(tui): recording proxies reconstruct pre-segmented styled runs
- Performance improvements
- perf(tui): single StringBuilder pass in run->sentinel-segment
- Performance fixes for TUI!
- perf(tui): halve styled-line paint allocation via sentinel split
- perf(tui): skip grapheme array on plain lines in paint-styled-line!
- Bump lanterna
- deps(tui): bump com.blockether/lanterna to 3.1.5-vis.32
- Improve compiler error reporting
- perf(tui): identity-memoize layout height-key vector
- fix(clj-test): honor run_tests :dir so sibling-project tests hit their own nREPL
- perf(tui): O(log n) binary-search visible-window for scroll layout
- perf(tui): replace pass-1 est mapv with primitive transient loop
- perf(tui): cache last-bubble tail projection; coalesce tab-switch refresh
- Performance fixes
- fix(prompt): resolve guidance and error rendering regressions
- Fixes to rendering
- feat: refine prompts, errors, and TUI caching
- Stage changes to prompts
- Prompt changes, tui optimizations
- Fixes to highlighting
- Test runner fixes
- Gateway fixes
- Update language surface contract
- Fixes to prompt and python env
- Optimize prompt
- test: align failing tests with current code
- style: reformat with zprint (.zprint.edn) across src, extensions, test
- chore: scrub residual telegram & web-channel mentions from comments and docs
- refactor(gateway): resolve workspace via live-env fallback so root ops work pre-first-turn
- chore(channels): remove telegram bot channel
- fix(gateway): decouple SSE delivery from the turn thread via bounded per-connection queues
- refactor(telegram): require transcript directly, drop requiring-resolve
- fix(transcript): make HTML session export work without channel-web
- fix(locks): drop obsolete call-py monitor, bound close!/close-all! turn-lock waits
- chore(channels): remove web channel and react-native companion
- refactor(env-python): one session context, one shared engine — pure-JVM renderer, in-context parser
- chore(deps): bump tree-sitter-language-pack to 1.12.3-blockether.18
- fix(outline): surface the native cause, not opaque "FFI call failed"
- fix(env-python): freeze-proof every GraalPy context + dict-safe ntr results
- docs: add full security audit (AUDIT.md)
- feat(loop): self-heal empty model replies via svar 0.7.63 same-model resend
- Revert "fix(security): bound gateway JSON request body to 4 MiB (#6)"
- fix(security): bound gateway JSON request body to 4 MiB (#6)
- fix(security): allowlist markdown link schemes in server render (#2)
- fix(editing): bound nearest-existing-dir climb to allowed roots; drop stale ls test
- feat(editing): climb missing search paths to nearest existing dir + report missing_paths
- refactor(rg): search paths as named (file OR dir), skip missing
- fix(security): harden credential storage and token comparison (Batch A)
- fix(python): seed apropos/doc for aliased extension symbols; apropos returns {name: gist} dict; clarify mcp double- vs single-underscore naming
- chore(deps): update dependencies via antq
- chore(deps): bump com.blockether/fff to 0.10.0-2
- fix(editing): rg/find resolve paths to nearest existing directory instead of erroring
- fix(clojure): reuse one nREPL session per connection + eval-based (+ 1 1) health check in ctx
- refactor(repl): remove bin/dev launcher and clj_repl references
- fix(clojure): fail eval fast on nREPL eval-error, interrupt the eval on timeout
- feat(language-surface): aggregate lint findings by path
- fix(channel-tui): keep the cost/token bubble footer on a cancelled turn that spent tokens
- fix(loop): normalize svar 0.7 canonical token usage + append-only live tool-code fence
- test(language-clojure): cover blank snippet defaults
- feat(introspection): include session modified time
- fix(language-clojure): ignore blank snippet defaults
- fix(channel-tui): expand tabs before markdown wrapping
- feat(paramiko): support key generation in shim
- fix(channel-tui): preserve account plan quota windows
- docs(ctx-engine): clarify compact-src docstring
- feat(channel-tui): tint diff fence add/del rows and fix scrollbar flicker
- refactor(foundation-search): drop Exa MCP env toggles from extension registration
- feat(channel-web): colorize language-diff fences in static export
- fix(channel-tui): read gateway project fields by string key
- docs(fold): require full workspace-relative path:line anchors in gists
- big refactor
- feat(python-sandbox): auto-settle deferred tool calls on subscript/len/in
- fix(tui): wire Esc to clear the pending-sends queue
- fix(clojure): discard unresponsive nREPL connections after evaluation timeout
- feat(python-cli): forward script argv and caller env into vis python sandbox
- fix(channel-tui): reserve exact inline-image box from real terminal cell size
- fix(tui): stop slash/file suggestion overlay flicker during live stream
- fix(tui): ellipsize bubble footer meta line on narrow terminals
- fix(shim-matplotlib): resolve per-element hex color lists without float() crash
- fix(loop): eliminate boxed-math + recur-primitive warnings in re-entrant park/retry loop
- fix(channel-tui): gate provider-limits poll resolve to cut idle CPU
- fix(transcript): fence folded-gist body so it renders verbatim
- fix(clojure-test-runner): silence framework reporter, structured failure digest
- feat(self-docs): render vis_docs op-card as a table
- perf(providers): cache fleet enumeration for footer-frequency reads (#29)
- docs(readme): correct java prereq to 25+
- chore(docs): drop Windows/PowerShell support from docs, readme, and installers
- fix(test-runner): pr-str result under pinned print vars to survive truncating nREPL sessions
- fix(self-docs): treat blank/absent vis_docs slug as list request
- fix(gateway): parse /v1/events sids as UUIDs and persist cancel stamp
- feat(editing): name the searched directory scope in rg & find_files op-card headlines
- fix(loop): make the native-tool park re-entrant so nested run_tests keeps its budget
- fix(compaction): show fold card savings as % of window, not a rising projected level
- docs(channel-tui): document queue, cancel & Ctrl+C behavior
- feat(compaction): project next-request % on fold cards and freeze unbounded fold selectors
- fix(channel-tui): let Ctrl+C quit while a cancel is already in flight

### Package changes

#### com.blockether/vis
- feat: harden context handling and push notifications (445e449fd)
- fix(runtime): rescue provider auth failures (2b51f2973)
- fix(companion): prepare manual iOS archives (d15887c94)
- fix(loop): let repeated actions continue (fd36551a1)
- feat(companion): automate TestFlight releases (17596e521)
- fix: harden gateway compatibility and runtime lifecycle (690669489)
- fix(gateway): validate transcript window parameters (bc23c3cb9)
- feat: page companion transcripts and clarify shell calls (9091fb3d1)
- fix: streamline queued polling and session surfaces (7c6bc8b19)
- test: synchronize interrupted gather child (24f5604a9)
- fix: harden session recovery and provider surfaces (96d755216)
- fix(ci): restore local provider presets (9ecddf6ac)
- feat: harden queues, tools, and companion (5d773f2cf)
- fix(gateway): refresh stall watchdog on real progress (553626fe1)
- companion: canonical type scale, line-height in the scale, taller session header (f095e603a)
- perf(search): delegate all ignore rules to fff and remove the Clojure filesystem walk (760197012)
- fix(queue): images in queued turns render as chips, not raw paths (5c5e4c6e5)
- fix(companion): smaller composer text and narrower +/mic buttons on phone (dc16e6641)
- fix(companion): center the model caption below the composer and add spacing from the screen edge (75869fb6f)
- perf(companion): cache /v1/router for 5 minutes and prefetch it at connect (90474b8ce)
- fix(companion): New session back to solid primary; Share chip primary (955a1fa32)
- fix(companion): model badge spans the composer width (e6d773d80)
- fix(companion): model badge centered below the composer box, smaller (043ee1209)
- fix(companion): smaller Button chrome; sessions header actions share one palette (2e76aa43c)
- fix(companion): shrink session header chrome; move model picker under the composer as a badge (e8bf1f0b8)
- fix(companion): shrink composer + chrome — 36px icon buttons, smaller input text, 12px base (c46fe10ba)
- style(companion): bold button labels, smaller buttons and input text (78651b508)
- fix(companion): point Capacitor ios.scheme at the real Xcode scheme (26d282c43)
- feat(providers): per-gateway providers, gateway-side auth, and session model pinning (ae734a66f)
- perf(search): canonical pooled-fff search path (6e71ab1e5)
- fix(lint): clear every eslint + clj-kondo finding (dc0af88d3)
- feat(tui): flatten dialog, footer, and button chrome onto terminal background (3bbf8f888)
- Show authenticated OAuth providers in Router/Models manager (776afc717)
- deps: bump svar to 0.7.77 (claude-opus-5) (54ea9c8e2)
- Upstream vis config (4d4e34a10)
- Move network egress config under jail.network, gated by jail.enabled (20c3e3521)
- Fix fold-card savings note breaking intent recording; type levels param (b3aedb4d6)
- Fold card always reports savings, even a no-op re-fold (b4914e5cc)
- chore: sync working tree (b1a3ee0e1)
- fix(companion): point session search client at /v1/sessions/actions/search (ecf9b20d2)
- fix(sandbox): align config-spec test + docs to jail.enabled rename (off by default) (1e629070a)
- Session search: title-first transcript preview across TUI and Companion (762455312)
- Group GitHub Copilot tiers and filter to active variant (#47, #48) (00ef8a991)
- chore: working-tree updates (companion screens, copilot provider) (850cfb30f)
- Normalize toggle values to strings; surface config-denial hint in access view (379d5d9e1)
- chore(deps): bump tree-sitter-language-pack to 1.12.3-blockether.23 (acffb332c)
- vis-companion: TS7-compatible capacitor config codegen + build:ios (945833600)
- chore(sandbox): sandbox off by default; config-spec rooted paths + deny-exec + ports; net-probe; docs + repo-wide reformat (82db9d860)
- Fix lint warning in oauth_test and stage pending workspace changes (5ca75032c)
- Fixes (0b734bad0)
- feat(providers): surface & route authenticated OAuth providers; bound gather pool (403e7982c)
- Suggest Tailscale IP when pairing a loopback-bound gateway (a60702ba5)
- feat(streaming): distinct native-call preview phase + svar 0.7.75 (b2488cca3)
- fix(streaming): render native tool previews distinctly (b14c1ec69)
- fix(tui): scope Codex verbosity to session provider (e4fa8fa83)
- chore(deps): bump tree-sitter-language-pack .20 -> .21 (TSX value bindings + arities) (30396f84c)
- chore(deps): bump tree-sitter-language-pack to 1.12.3-blockether.20 (1d8a6a28d)
- feat(editing): struct_index range/ranges windows + resilient edit-kind resolution (929ff267c)
- feat(editing): fold rg into find_files (name+content search); assorted WIP (1f798cef4)
- feat(sandbox): per-session Seatbelt jail + gateway MITM egress proxy (6dad9340e)
- chore(deps): bump svar to 0.7.73 (health-gated connect-blip retry) (39497c64b)
- chore: remove committed transcript scratch artifacts (546f44e2e)
- Fix ForeignObject leak in session_state transcript projection (846a29df6)
- feat(transcript): canonical /export dialog with gateway md+html routes (1f090ce6f)
- feat(transcript): surface python stdout and attachments in transcript (#40) (5bab7111e)
- fix(env-python): make tool failures catchable in-block (#42) (a0353dd0a)
- Fix Blockether light theme tab colors and dialog margins (d8d06f748)
- fix(paramiko): drop shared MINA SSHD io-factory so every server negotiates (a4f71b963)
- Render fixes (cf9b43414)
- fix(paramiko-shim): self-reap MINA sshd host-side on session close (3b5bbeff2)
- fix(gateway/bus): treat turn.cancelled as terminal in hydrate! (1e82589d2)
- fix(channel-tui): declare flatland/ordered dep + align queue-close test (88668e84d)
- fix(prompt): gate user-pasted images on model vision + steer PIL fallback (be8cf6554)
- deps: bump com.blockether/bridge 0.1.2 -> 0.2.1 (bc7ef6ad4)
- Fix cat tool to accept all-kwargs spec map with path key (9cfef1a60)
- fix(editing): steer append_child/prepend_child used with a NAME locator (781f4bf47)
- fix: preserve summary-only printed results (aff9a70b6)
- deps: bump svar 0.7.69 -> 0.7.70 (transient-message classifier: statusless/wrapper/gRPC transients + mid-stream code casing) (e97085cfb)
- fix(tui): Linux clipboard OSC 52 fallback + scroll-safe transcript copy (6803f3396)
- Remove Piper TTS (speaking) from voice extension (cb60b8e08)
- Fix the errors (afe668357)
- wip: in-progress vis changes (3efbfa51d)
- chore(deps): bump com.blockether/svar 0.7.66 -> 0.7.67 (catalog-driven Copilot vision) (a057751a2)
- chore(deps): bump com.blockether/svar 0.7.65 -> 0.7.66 (6e93506f2)
- Optimizations (c847659af)
- Render doc/apropos native cards as authored markdown (5f28638c0)
- refactor(lint): drop redundant coercions; suppress clj-kondo false positives (62722c45b)
- style: blank line between all top-level forms (d6fd30b17)
- feat(clojure-format): report which backend formatted each result (4a140c50d)
- style: full-project cljfmt reformat (5f81e3684)
- fix(tui-magit): make status keybindings faithful to vanilla magit (bd8c1a958)
- fix(clojure-test): relativize fault file paths in repl-mode test output (075d68353)
- fix(python-cli): wire caller stdin into CLI context so -c/FILE can read sys.stdin (73d2c5e77)
- fix(self-docs): vis_docs both arities return {"pages": [...]} shape (c4bd0865e)
- Fixes to anchored editing (c9746b69d)
- fix(provider): name rejected tool schemas (8b7d86986)
- fix(tools): reject nonportable schema roots (836cd507b)
- fix(prompt): enforce compact actionable style (9ef8c92fc)
- perf(tui): drop lazy-mapcat counter atom in list->lines; StringBuilder CLI lists (1f9eb889c)
- docs(extensions): prefer native agent tools (c7e167e21)
- perf(render): drop per-list counter atoms for pure map-indexed (d1cf76102)
- Performance improvements (5857ca85b)
- Performance fixes for TUI! (cb2460d7a)
- Bump lanterna (cf28b89fb)
- Improve compiler error reporting (4b96c7cd5)
- fix(clj-test): honor run_tests :dir so sibling-project tests hit their own nREPL (8cde86af8)
- perf(tui): cache last-bubble tail projection; coalesce tab-switch refresh (4b2acd233)
- Performance fixes (8be5edce6)
- fix(prompt): resolve guidance and error rendering regressions (9b53851aa)
- Fixes to rendering (8d80c62cf)
- feat: refine prompts, errors, and TUI caching (ae55718d0)
- Stage changes to prompts (72916fea4)
- Prompt changes, tui optimizations (ecf8c0edc)
- Fixes to highlighting (b4d1c8dfe)
- Test runner fixes (2b1e8f754)
- Gateway fixes (ad3ff3325)
- Update language surface contract (bebfe1cdd)
- Fixes to prompt and python env (14a075275)
- Optimize prompt (98d24612f)
- test: align failing tests with current code (6810dff21)
- style: reformat with zprint (.zprint.edn) across src, extensions, test (7eecbe1e6)
- chore: scrub residual telegram & web-channel mentions from comments and docs (1135b69c9)
- refactor(gateway): resolve workspace via live-env fallback so root ops work pre-first-turn (bdb475d40)
- chore(channels): remove telegram bot channel (503f82937)
- fix(gateway): decouple SSE delivery from the turn thread via bounded per-connection queues (0c5fca9f9)
- fix(transcript): make HTML session export work without channel-web (e47208045)
- fix(locks): drop obsolete call-py monitor, bound close!/close-all! turn-lock waits (5ede59ced)
- chore(channels): remove web channel and react-native companion (d73b78a4e)
- refactor(env-python): one session context, one shared engine — pure-JVM renderer, in-context parser (1dea108d3)
- chore(deps): bump tree-sitter-language-pack to 1.12.3-blockether.18 (48996c12c)
- fix(outline): surface the native cause, not opaque "FFI call failed" (35711bbb4)
- fix(env-python): freeze-proof every GraalPy context + dict-safe ntr results (5bd507d9b)
- docs: add full security audit (AUDIT.md) (59e4c13bf)
- feat(loop): self-heal empty model replies via svar 0.7.63 same-model resend (703e76484)
- Revert "fix(security): bound gateway JSON request body to 4 MiB (#6)" (dd9899ff8)
- fix(security): bound gateway JSON request body to 4 MiB (#6) (ada976fa7)
- fix(security): allowlist markdown link schemes in server render (#2) (eef312469)
- fix(editing): bound nearest-existing-dir climb to allowed roots; drop stale ls test (164ad4b19)
- feat(editing): climb missing search paths to nearest existing dir + report missing_paths (b3d9bfd1f)
- refactor(rg): search paths as named (file OR dir), skip missing (eb0e2fc7a)
- fix(security): harden credential storage and token comparison (Batch A) (4c63a2534)
- fix(python): seed apropos/doc for aliased extension symbols; apropos returns {name: gist} dict; clarify mcp double- vs single-underscore naming (1d55f071f)
- chore(deps): update dependencies via antq (de1c707ff)
- chore(deps): bump com.blockether/fff to 0.10.0-2 (0a98070dd)
- fix(editing): rg/find resolve paths to nearest existing directory instead of erroring (0cbc9f802)
- fix(clojure): reuse one nREPL session per connection + eval-based (+ 1 1) health check in ctx (74852acea)
- refactor(repl): remove bin/dev launcher and clj_repl references (05f9ebaa2)
- feat(language-surface): aggregate lint findings by path (7b5cbbc63)
- fix(loop): normalize svar 0.7 canonical token usage + append-only live tool-code fence (dc04a9a8f)
- feat(introspection): include session modified time (e85582900)
- feat(paramiko): support key generation in shim (86df6895d)
- fix(channel-tui): preserve account plan quota windows (3e3546dd5)
- docs(ctx-engine): clarify compact-src docstring (cdf6bfa68)
- feat(channel-tui): tint diff fence add/del rows and fix scrollbar flicker (928c43b56)
- docs(fold): require full workspace-relative path:line anchors in gists (c158a5b5b)
- big refactor (be1dbaa62)
- feat(python-sandbox): auto-settle deferred tool calls on subscript/len/in (a7584b3fe)
- feat(python-cli): forward script argv and caller env into vis python sandbox (3c0552d57)
- fix(tui): stop slash/file suggestion overlay flicker during live stream (a3cf4971e)
- fix(tui): ellipsize bubble footer meta line on narrow terminals (cad17abdb)
- fix(shim-matplotlib): resolve per-element hex color lists without float() crash (42127aacc)
- fix(loop): eliminate boxed-math + recur-primitive warnings in re-entrant park/retry loop (5a6aa5721)
- fix(transcript): fence folded-gist body so it renders verbatim (b1f7baf9c)
- feat(self-docs): render vis_docs op-card as a table (9af4039c9)
- perf(providers): cache fleet enumeration for footer-frequency reads (#29) (bd821219f)
- docs(readme): correct java prereq to 25+ (e8e01f2f3)
- chore(docs): drop Windows/PowerShell support from docs, readme, and installers (47056f6ca)
- fix(self-docs): treat blank/absent vis_docs slug as list request (4de0642ef)
- fix(gateway): parse /v1/events sids as UUIDs and persist cancel stamp (fc79477ce)
- feat(editing): name the searched directory scope in rg & find_files op-card headlines (3e30c97ea)
- fix(loop): make the native-tool park re-entrant so nested run_tests keeps its budget (2aceff86c)
- fix(compaction): show fold card savings as % of window, not a rising projected level (e5b277650)
- docs(channel-tui): document queue, cancel & Ctrl+C behavior (2673fbf62)
- feat(compaction): project next-request % on fold cards and freeze unbounded fold selectors (a8f835102)
- fix(channel-tui): let Ctrl+C quit while a cancel is already in flight (f5d09ea93)

#### com.blockether/vis-channel-tui
- feat: harden context handling and push notifications (445e449fd)
- fix: harden gateway compatibility and runtime lifecycle (690669489)
- fix: harden session recovery and provider surfaces (96d755216)
- fix(tui): keep navigator scroll arithmetic primitive (30891138f)
- feat: harden queues, tools, and companion (5d773f2cf)
- fix(queue): images in queued turns render as chips, not raw paths (5c5e4c6e5)
- perf(companion): cache /v1/router for 5 minutes and prefetch it at connect (90474b8ce)
- feat(providers): per-gateway providers, gateway-side auth, and session model pinning (ae734a66f)
- feat(tui): flatten dialog, footer, and button chrome onto terminal background (3bbf8f888)
- Show authenticated OAuth providers in Router/Models manager (776afc717)
- chore: sync working tree (b1a3ee0e1)
- Session search: title-first transcript preview across TUI and Companion (762455312)
- Group GitHub Copilot tiers and filter to active variant (#47, #48) (00ef8a991)
- Merge remote-tracking branch 'origin/main' (ecfb8df36)
- Normalize toggle values to strings; surface config-denial hint in access view (379d5d9e1)
- chore(tui): channel-tui dialog/test updates (69e1f775e)
- chore(deps): bump tree-sitter-language-pack to 1.12.3-blockether.23 (acffb332c)
- chore(sandbox): sandbox off by default; config-spec rooted paths + deny-exec + ports; net-probe; docs + repo-wide reformat (82db9d860)
- Fix lint warning in oauth_test and stage pending workspace changes (5ca75032c)
- Fixes (0b734bad0)
- feat(providers): surface & route authenticated OAuth providers; bound gather pool (403e7982c)
- feat(streaming): distinct native-call preview phase + svar 0.7.75 (b2488cca3)
- fix(streaming): render native tool previews distinctly (b14c1ec69)
- fix(tui): scope Codex verbosity to session provider (e4fa8fa83)
- feat(editing): fold rg into find_files (name+content search); assorted WIP (1f798cef4)
- feat(sandbox): per-session Seatbelt jail + gateway MITM egress proxy (6dad9340e)
- Fix ForeignObject leak in session_state transcript projection (846a29df6)
- feat(transcript): canonical /export dialog with gateway md+html routes (1f090ce6f)
- feat(transcript): surface python stdout and attachments in transcript (#40) (5bab7111e)
- Fix Blockether light theme tab colors and dialog margins (d8d06f748)
- Render fixes (cf9b43414)
- fix(channel-tui): restore result-row copy alignment for pre-indented output (88a58bf47)
- fix(channel-tui): declare flatland/ordered dep + align queue-close test (88668e84d)
- fix(prompt): gate user-pasted images on model vision + steer PIL fallback (be8cf6554)
- fix(editing): steer append_child/prepend_child used with a NAME locator (781f4bf47)
- deps: bump svar 0.7.69 -> 0.7.70 (transient-message classifier: statusless/wrapper/gRPC transients + mid-stream code casing) (e97085cfb)
- fix(tui): Linux clipboard OSC 52 fallback + scroll-safe transcript copy (6803f3396)
- Remove Piper TTS (speaking) from voice extension (cb60b8e08)
- Optimizations (c847659af)
- refactor(lint): drop redundant coercions; suppress clj-kondo false positives (62722c45b)
- style: blank line between all top-level forms (d6fd30b17)
- style: full-project cljfmt reformat (5f81e3684)
- fix(tui-magit): make status keybindings faithful to vanilla magit (bd8c1a958)
- fix(clojure-test): relativize fault file paths in repl-mode test output (075d68353)
- fix(python-cli): wire caller stdin into CLI context so -c/FILE can read sys.stdin (73d2c5e77)
- fix(self-docs): vis_docs both arities return {"pages": [...]} shape (c4bd0865e)
- perf(tui): drop lazy-mapcat counter atom in list->lines; StringBuilder CLI lists (1f9eb889c)
- test(tui): recording proxies reconstruct pre-segmented styled runs (08c3e66f5)
- Performance improvements (5857ca85b)
- perf(tui): single StringBuilder pass in run->sentinel-segment (5ed478b6b)
- Performance fixes for TUI! (cb2460d7a)
- perf(tui): halve styled-line paint allocation via sentinel split (64e4d6db0)
- perf(tui): skip grapheme array on plain lines in paint-styled-line! (285a07af4)
- deps(tui): bump com.blockether/lanterna to 3.1.5-vis.32 (ba40cc26a)
- Improve compiler error reporting (4b96c7cd5)
- perf(tui): identity-memoize layout height-key vector (5f32d67d6)
- perf(tui): O(log n) binary-search visible-window for scroll layout (0b01e116f)
- perf(tui): replace pass-1 est mapv with primitive transient loop (f64f5dfdb)
- perf(tui): cache last-bubble tail projection; coalesce tab-switch refresh (4b2acd233)
- Performance fixes (8be5edce6)
- Fixes to rendering (8d80c62cf)
- feat: refine prompts, errors, and TUI caching (ae55718d0)
- Prompt changes, tui optimizations (ecf8c0edc)
- Fixes to highlighting (b4d1c8dfe)
- Test runner fixes (2b1e8f754)
- Gateway fixes (ad3ff3325)
- Update language surface contract (bebfe1cdd)
- Fixes to prompt and python env (14a075275)
- Optimize prompt (98d24612f)
- chore: scrub residual telegram & web-channel mentions from comments and docs (1135b69c9)
- fix(python): seed apropos/doc for aliased extension symbols; apropos returns {name: gist} dict; clarify mcp double- vs single-underscore naming (1d55f071f)
- chore(deps): update dependencies via antq (de1c707ff)
- fix(editing): rg/find resolve paths to nearest existing directory instead of erroring (0cbc9f802)
- fix(clojure): reuse one nREPL session per connection + eval-based (+ 1 1) health check in ctx (74852acea)
- refactor(repl): remove bin/dev launcher and clj_repl references (05f9ebaa2)
- fix(channel-tui): keep the cost/token bubble footer on a cancelled turn that spent tokens (ab7560bab)
- fix(channel-tui): expand tabs before markdown wrapping (a1cd5b01e)
- fix(channel-tui): preserve account plan quota windows (3e3546dd5)
- feat(channel-tui): tint diff fence add/del rows and fix scrollbar flicker (928c43b56)
- fix(channel-tui): read gateway project fields by string key (aa61779e0)
- big refactor (be1dbaa62)
- fix(tui): wire Esc to clear the pending-sends queue (f147d7b7c)
- fix(channel-tui): reserve exact inline-image box from real terminal cell size (ca7b9426d)
- fix(tui): stop slash/file suggestion overlay flicker during live stream (a3cf4971e)
- fix(tui): ellipsize bubble footer meta line on narrow terminals (cad17abdb)
- fix(channel-tui): gate provider-limits poll resolve to cut idle CPU (171abd2bf)
- perf(providers): cache fleet enumeration for footer-frequency reads (#29) (bd821219f)
- docs(channel-tui): document queue, cancel & Ctrl+C behavior (2673fbf62)
- fix(channel-tui): let Ctrl+C quit while a cancel is already in flight (f5d09ea93)

#### com.blockether/vis-foundation-bridge
- feat(providers): per-gateway providers, gateway-side auth, and session model pinning (ae734a66f)
- Fixes (0b734bad0)
- deps: bump com.blockether/bridge 0.1.2 -> 0.2.1 (bc7ef6ad4)
- style: full-project cljfmt reformat (5f81e3684)
- Fixes to rendering (8d80c62cf)
- Fixes to highlighting (b4d1c8dfe)
- fix(channel-tui): let Ctrl+C quit while a cancel is already in flight (f5d09ea93)

#### com.blockether/vis-foundation-search
- feat: harden queues, tools, and companion (5d773f2cf)
- feat(tui): flatten dialog, footer, and button chrome onto terminal background (3bbf8f888)
- style: blank line between all top-level forms (d6fd30b17)
- style: full-project cljfmt reformat (5f81e3684)
- Bump lanterna (cf28b89fb)
- Improve compiler error reporting (4b96c7cd5)
- Fixes to highlighting (b4d1c8dfe)
- chore: scrub residual telegram & web-channel mentions from comments and docs (1135b69c9)
- refactor(repl): remove bin/dev launcher and clj_repl references (05f9ebaa2)
- refactor(foundation-search): drop Exa MCP env toggles from extension registration (6bce7d3a0)
- big refactor (be1dbaa62)
- fix(channel-tui): let Ctrl+C quit while a cancel is already in flight (f5d09ea93)

#### com.blockether/vis-foundation-voice
- feat(providers): per-gateway providers, gateway-side auth, and session model pinning (ae734a66f)
- feat(streaming): distinct native-call preview phase + svar 0.7.75 (b2488cca3)
- Remove Piper TTS (speaking) from voice extension (cb60b8e08)
- style: blank line between all top-level forms (d6fd30b17)
- style: full-project cljfmt reformat (5f81e3684)
- fix(prompt): resolve guidance and error rendering regressions (9b53851aa)
- Fixes to rendering (8d80c62cf)
- Fixes to highlighting (b4d1c8dfe)
- chore: scrub residual telegram & web-channel mentions from comments and docs (1135b69c9)
- chore(deps): update dependencies via antq (de1c707ff)
- big refactor (be1dbaa62)
- fix(channel-tui): let Ctrl+C quit while a cancel is already in flight (f5d09ea93)

#### com.blockether/vis-language-clojure
- fix: harden session recovery and provider surfaces (96d755216)
- feat: harden queues, tools, and companion (5d773f2cf)
- companion: canonical type scale, line-height in the scale, taller session header (f095e603a)
- feat(tui): flatten dialog, footer, and button chrome onto terminal background (3bbf8f888)
- Show authenticated OAuth providers in Router/Models manager (776afc717)
- chore(sandbox): sandbox off by default; config-spec rooted paths + deny-exec + ports; net-probe; docs + repo-wide reformat (82db9d860)
- Fixes (0b734bad0)
- feat(streaming): distinct native-call preview phase + svar 0.7.75 (b2488cca3)
- feat(editing): fold rg into find_files (name+content search); assorted WIP (1f798cef4)
- Render fixes (cf9b43414)
- fix(editing): steer append_child/prepend_child used with a NAME locator (781f4bf47)
- deps: bump svar 0.7.69 -> 0.7.70 (transient-message classifier: statusless/wrapper/gRPC transients + mid-stream code casing) (e97085cfb)
- Optimizations (c847659af)
- refactor(lint): drop redundant coercions; suppress clj-kondo false positives (62722c45b)
- style: blank line between all top-level forms (d6fd30b17)
- feat(clojure-format): report which backend formatted each result (4a140c50d)
- style: full-project cljfmt reformat (5f81e3684)
- fix(clojure-test): relativize fault file paths in repl-mode test output (075d68353)
- Fixes to anchored editing (c9746b69d)
- Performance fixes for TUI! (cb2460d7a)
- Improve compiler error reporting (4b96c7cd5)
- fix(clj-test): honor run_tests :dir so sibling-project tests hit their own nREPL (8cde86af8)
- Performance fixes (8be5edce6)
- Prompt changes, tui optimizations (ecf8c0edc)
- Fixes to highlighting (b4d1c8dfe)
- Test runner fixes (2b1e8f754)
- Gateway fixes (ad3ff3325)
- Update language surface contract (bebfe1cdd)
- Fixes to prompt and python env (14a075275)
- Optimize prompt (98d24612f)
- chore(deps): update dependencies via antq (de1c707ff)
- fix(editing): rg/find resolve paths to nearest existing directory instead of erroring (0cbc9f802)
- fix(clojure): reuse one nREPL session per connection + eval-based (+ 1 1) health check in ctx (74852acea)
- refactor(repl): remove bin/dev launcher and clj_repl references (05f9ebaa2)
- fix(clojure): fail eval fast on nREPL eval-error, interrupt the eval on timeout (2361ecb6e)
- test(language-clojure): cover blank snippet defaults (9e398bd6b)
- fix(language-clojure): ignore blank snippet defaults (f9c9490c1)
- big refactor (be1dbaa62)
- fix(clojure): discard unresponsive nREPL connections after evaluation timeout (47fc63e2c)
- fix(clojure-test-runner): silence framework reporter, structured failure digest (bc84dd95e)
- perf(providers): cache fleet enumeration for footer-frequency reads (#29) (bd821219f)
- fix(test-runner): pr-str result under pinned print vars to survive truncating nREPL sessions (dfa51f7dd)
- fix(channel-tui): let Ctrl+C quit while a cancel is already in flight (f5d09ea93)

#### com.blockether/vis-language-python
- fix: harden session recovery and provider surfaces (96d755216)
- companion: canonical type scale, line-height in the scale, taller session header (f095e603a)
- feat(tui): flatten dialog, footer, and button chrome onto terminal background (3bbf8f888)
- Show authenticated OAuth providers in Router/Models manager (776afc717)
- Fixes (0b734bad0)
- feat(editing): fold rg into find_files (name+content search); assorted WIP (1f798cef4)
- style: blank line between all top-level forms (d6fd30b17)
- style: full-project cljfmt reformat (5f81e3684)
- Fixes to highlighting (b4d1c8dfe)
- fix(channel-tui): let Ctrl+C quit while a cancel is already in flight (f5d09ea93)

#### com.blockether/vis-language-typescript-bun
- companion: canonical type scale, line-height in the scale, taller session header (f095e603a)
- feat(tui): flatten dialog, footer, and button chrome onto terminal background (3bbf8f888)
- Show authenticated OAuth providers in Router/Models manager (776afc717)
- Fixes (0b734bad0)
- feat(editing): fold rg into find_files (name+content search); assorted WIP (1f798cef4)
- style: blank line between all top-level forms (d6fd30b17)
- style: full-project cljfmt reformat (5f81e3684)
- Fixes to highlighting (b4d1c8dfe)
- fix(channel-tui): let Ctrl+C quit while a cancel is already in flight (f5d09ea93)

#### com.blockether/vis-persistance-sqlite
- feat: harden context handling and push notifications (445e449fd)
- fix(runtime): rescue provider auth failures (2b51f2973)
- feat(providers): per-gateway providers, gateway-side auth, and session model pinning (ae734a66f)
- chore: sync working tree (b1a3ee0e1)
- Normalize toggle values to strings; surface config-denial hint in access view (379d5d9e1)
- chore(deps): bump tree-sitter-language-pack to 1.12.3-blockether.23 (acffb332c)
- chore(sandbox): sandbox off by default; config-spec rooted paths + deny-exec + ports; net-probe; docs + repo-wide reformat (82db9d860)
- Fix lint warning in oauth_test and stage pending workspace changes (5ca75032c)
- feat(editing): fold rg into find_files (name+content search); assorted WIP (1f798cef4)
- feat(sandbox): per-session Seatbelt jail + gateway MITM egress proxy (6dad9340e)
- style: blank line between all top-level forms (d6fd30b17)
- style: full-project cljfmt reformat (5f81e3684)
- Fixes to highlighting (b4d1c8dfe)
- Gateway fixes (ad3ff3325)
- Fixes to prompt and python env (14a075275)
- chore: scrub residual telegram & web-channel mentions from comments and docs (1135b69c9)
- fix(security): harden credential storage and token comparison (Batch A) (4c63a2534)
- fix(python): seed apropos/doc for aliased extension symbols; apropos returns {name: gist} dict; clarify mcp double- vs single-underscore naming (1d55f071f)
- chore(deps): update dependencies via antq (de1c707ff)
- big refactor (be1dbaa62)
- fix(channel-tui): let Ctrl+C quit while a cancel is already in flight (f5d09ea93)

#### com.blockether/vis-provider-anthropic
- feat(providers): per-gateway providers, gateway-side auth, and session model pinning (ae734a66f)
- Fix lint warning in oauth_test and stage pending workspace changes (5ca75032c)
- Fixes (0b734bad0)
- style: blank line between all top-level forms (d6fd30b17)
- style: full-project cljfmt reformat (5f81e3684)
- Fixes to highlighting (b4d1c8dfe)
- chore(deps): update dependencies via antq (de1c707ff)
- fix(channel-tui): let Ctrl+C quit while a cancel is already in flight (f5d09ea93)

#### com.blockether/vis-provider-github-copilot
- feat(providers): per-gateway providers, gateway-side auth, and session model pinning (ae734a66f)
- chore: sync working tree (b1a3ee0e1)
- Group GitHub Copilot tiers and filter to active variant (#47, #48) (00ef8a991)
- chore: working-tree updates (companion screens, copilot provider) (850cfb30f)
- Fixes (0b734bad0)
- style: blank line between all top-level forms (d6fd30b17)
- style: full-project cljfmt reformat (5f81e3684)
- Fixes to highlighting (b4d1c8dfe)
- chore(deps): update dependencies via antq (de1c707ff)
- fix(channel-tui): let Ctrl+C quit while a cancel is already in flight (f5d09ea93)

#### com.blockether/vis-provider-openai-codex
- feat(providers): per-gateway providers, gateway-side auth, and session model pinning (ae734a66f)
- Normalize toggle values to strings; surface config-denial hint in access view (379d5d9e1)
- Fix lint warning in oauth_test and stage pending workspace changes (5ca75032c)
- Fixes (0b734bad0)
- feat(streaming): distinct native-call preview phase + svar 0.7.75 (b2488cca3)
- style: blank line between all top-level forms (d6fd30b17)
- style: full-project cljfmt reformat (5f81e3684)
- Fixes to highlighting (b4d1c8dfe)
- chore(deps): update dependencies via antq (de1c707ff)
- big refactor (be1dbaa62)
- fix(channel-tui): let Ctrl+C quit while a cancel is already in flight (f5d09ea93)

#### com.blockether/vis-provider-standard
- fix(ci): restore local provider presets (9ecddf6ac)
- Fixes (0b734bad0)
- style: full-project cljfmt reformat (5f81e3684)
- Fixes to highlighting (b4d1c8dfe)
- Optimize prompt (98d24612f)
- fix(channel-tui): let Ctrl+C quit while a cancel is already in flight (f5d09ea93)

#### com.blockether/vis-provider-zai
- Fixes (0b734bad0)
- style: full-project cljfmt reformat (5f81e3684)
- Fixes to highlighting (b4d1c8dfe)
- chore(deps): update dependencies via antq (de1c707ff)
- fix(channel-tui): let Ctrl+C quit while a cancel is already in flight (f5d09ea93)

#### com.blockether/vis-workspace-rift
- feat(editing): fold rg into find_files (name+content search); assorted WIP (1f798cef4)
- fix(tui): Linux clipboard OSC 52 fallback + scroll-safe transcript copy (6803f3396)
- style: full-project cljfmt reformat (5f81e3684)
- Fixes to highlighting (b4d1c8dfe)
- big refactor (be1dbaa62)
- fix(channel-tui): let Ctrl+C quit while a cancel is already in flight (f5d09ea93)

### Changed
- feat(workspace): rename `/draft-fresh` slash command to `/draft-blank` (empty drafts start with no HEAD files)

## [v0.1.4] - 2026-07-16

### Changed
- Revert "build(release): publish ONE canonical com.blockether/vis jar"
- build: publish ONE bundled com.blockether/vis jar instead of sibling packages
- build(release): publish ONE canonical com.blockether/vis jar
- feat(attachments): paint vis_attach images inline in the TUI
- perf(channel-tui): defer whole-bubble clipboard formatting to click time (#24)
- fix(shim-matplotlib): accept categorical (string) x/y on bar/barh
- ci(native): drop native-experiment.yml — no Intel/macos-13 build in the matrix
- fix(render): drop the 🖼 emoticon placeholder from :img nodes
- fix(language-surface): park run_tests outside the 30s native tool wall
- refactor(editing)!: remove the ls tool — find_files/outline/rg supersede it
- docs(prompt): enforce full-output access + python/shell narrowing across shell, mcp, bridge fragments
- Merge remote-tracking branch 'origin/main' into ci/native-free-runners
- ci(native): probe free macos-13 intel runner + gateway smoke test
- chore(verify): ratchet boxed-math baseline to 0
- fix(persist,ctx): keep realized non-lazy seqs in error :data instead of the {:vis/ref :expr} sentinel
- perf(boxed-math): eliminate the remaining 127 boxed-math warnings project-wide
- ci(native): build macOS arm64 release on free macos-15 runner
- ci(native): raise arm probe timeout to 240m, drop dead intel/linux probes
- feat(config,search): YAML config tiers + :search :include-gitignored-paths overlay (#23)
- fix(provider): retry pre-response TTFT timeouts
- feat(bench): add readable Vis transcripts
- fix(channel-tui): stop streaming FULL-frame spin from :scroll identity churn
- perf(boxed-math): primitive leaves in asr, persistance-sqlite, shim-sqlite3, attachments
- perf(boxed-math): coerce primitive leaves in shim-pil, format, foundation-search, file-picker
- perf(shims,shell,channel-web,channel-telegram): eliminate boxed math in cold render/format paths
- fix(transcript): keep bottom code-bg padding on expanded paste disclosure
- ci(native): add linux-x64 probe to native-experiment matrix
- perf(build): restore -Os + interpreter-only GraalPy (accidentally reverted)
- ci(native): trigger experiment on branch push
- ci(native): probe free macOS runners + env-tunable builder heap
- fix(gateway): drain a message queued after Esc as soon as the cancelled turn unwinds
- feat(compaction): session_fold receipt carries saved-tokens note and op-card headline
- fix(theme): add a ^double hint to rel-luminance to remove Math/abs reflection; baseline 1977->395
- feat(loop): show saved-token counts on fold summary cards
- docs(language-surface): document manual reload after editing source (no auto-reload)
- refactor(loop): clarify fold card wording (saved ~tokens / utilization %)
- fix(language-clojure): :only matches fully-qualified var names and errors on no-match
- refactor(loop,extension): park the native tool wall during slow setup instead of startup budgets
- fix(gateway): clear remaining boxed-math warnings in state.clj and server.clj
- chore(deps): bump svar to 0.7.62 (Responses-API "completed" clean-stop fix)
- fix(loop,gateway,language-surface): boxed-math cleanup + startup-aware native tool timeouts
- fix(loop): fail stuck native tool calls faster
- fix(native): use glibc-compatible FFF
- fix(editing): clean boxed math and tighten hashline error data
- fix(tui): compact provider limit footer resets
- fix(language-surface): name the lint target in the LINT_CODE headline
- ci: cache docs site dependencies
- ci: run docs site on java 25
- ci: upgrade actions to node24
- feat(cli): add `vis python` standalone interpreter exposing GraalPy sandbox + shims
- feat(context): surface reclaimed tokens + live utilization in fold readouts
- refactor(channel-tui): move box rule builders to lanterna
- ci: cache classpath dependencies
- refactor(channel-tui): reuse lanterna clamp and clear table boxed math
- fix(clojure): autostart repl_eval with stale id and dir
- fix(channel-tui): remove duplicate queued prompt echo
- fix(tui): improve project picker selection
- refactor(channel-tui): hoist canonical ^long clamp into primitives, dedup call sites
- fix(channel-tui): eliminate all boxed-math warnings across the TUI
- feat(shim-paramiko): add server-side API surface (ServerInterface/SFTPServer/…)
- chore: ignore prompt regression outputs
- style: format channel sources
- chore(lint): exclude generated Telemere vars
- feat(swe-bench): add GLM-5.2 effort parity evaluation
- fixup! fix(native): require tree-sitter platform artifact
- test: repair stale UI and editing contracts
- feat(eval): add provider-native reasoning effort
- fix(native): require tree-sitter platform artifact
- feat(editing): strip echo diffs from python_execution stdout for patch/write/struct_patch
- perf(channel-tui): eliminate boxed-math in render pipeline
- docs(graalpython): document the two Python surfaces (sandbox vs project interpreter)
- perf(loop): drop echo diff from patch/write results on model wire
- feat(language-python): run_tests handler with graalpy (default) + project pytest backends
- fix(channel-tui): keep a send-during-cancel in the editor, never queued
- perf(editing): primitive-hint diff-preview helpers in editing/core.clj
- perf(tui): primitive-hint components.clj justify-line/justify-segs
- perf(tui): long-hint provider.clj copilot dialogs + card painters
- feat(shim-pytest): pytest.main([paths]) discovers test files on disk (#19)
- chore(graal): re-baseline boxed-math ratchet to 2079 (external loop fix +1)
- refactor(channel-tui): delegate ANSI fold/slice to lanterna 3.1.5-vis.26
- fix(loop): key post-refresh 401 lag detection on recency, not token value
- feat(cat): mark non-contiguous slices with canonical ⋯ divider
- perf(tui): primitive-hint provider.clj + dialogs.clj leaf layout helpers
- fix(provider-github-copilot): subtract refresh margin on the refresh_in mint branch (#21)
- refactor(tui): move column layout kernels into lanterna fork (vis.25)
- chore: update python shims, docs, and tui channel
- perf(tui): primitive-hint dialog geometry producers to cut boxed math
- refactor(tui): collapse duplicate ellipsize into one lanterna-backed p/ellipsize
- perf(tui): move column measurement into lanterna fork (vis.24), delegate primitives
- perf(tui): primitive-hint render.clj input/geometry leaf helpers
- perf(tui): primitive-hint dialogs.clj leaf layout helpers to cut boxed math
- chore(graal): re-baseline boxed-math ratchet to 2270 (pre-existing drift; reflection now 0)
- fix(graal): add type hints to silence reflective calls + advertise sandbox shims
- Remove the leftovers
- feat(compaction): store fold summaries in cards; utilization retains only the current budget
- refactor(sqlite): squash migrations V1..V10 into a single consolidated V1__schema.sql
- chore: sync workspace changes across core, extensions, and docs
- feat(compaction): merge fold ledger into utilization as one-line readout
- feat(python-extensions): author LLM providers from Python
- feat(env-python): guard against GraalVM/Truffle version mismatch on --jvm
- chore: sync workspace changes across core, extensions, and docs
- perf(channel-tui,git): route footer git through gateway, drop dead client-side walks; sync cache TTL to poll
- fix(verify,reflection): make graal gate actually run + zero reflection warnings
- fix(loop): treat post-refresh 401 responses as propagation delays rather than invalid credentials
- fix(loop): mark invalid OAuth credentials across the gateway to prevent repeated refreshes
- fix(clojure): self-heal nrepl eviction and gate test runner on repl liveness
- perf(channel-tui): throttle render-loop scroll-ease to stop streaming CPU spin
- perf(build): shrink native image with -Os + interpreter-only GraalPy
- fix(build,ci): build native image on every commit for all platforms
- perf(channel-tui): input-text fast path + phase-tagged slow-frame logs
- fix(copilot): honor refresh_in to stop the 401 'IDE token expired' storm (#16)
- feat(self-docs): add per-page blurbs to vis_docs listing
- fix(loop): treat live thread interrupt as user cancel (#13)
- fix(gateway): converge auth-token rotation storm, graceful drain, DB-backed turn queue + auto-resume
- chore(deps): bump com.blockether/svar 0.7.59 -> 0.7.60 (models.dev-backed catalog, slim overlays, canonical :resets-at-ms)
- feat(gateway): multiplexed /v1/events — ONE SSE stream for many sessions
- perf(gateway/bus,repl-mgr): kill journal-scan churn + reap idle project REPLs
- feat(progress/web/tui): surface a live 'Vis is running: …' ticker for coarse activity
- fix(tui/render-test): assert the real coalesced flush contract
- fix(tui/shell): green the suite — resume duration bug + stale expectations
- perf(client/gateway/bridge): cut TUI typing lag + idle CPU/alloc
- perf(gateway/bus): adapt tailer polling to reduce idle CPU usage
- fix(gateway): reap orphaned event journals + JFR recordings; isolate draft store
- chore(rn-companion): harden app .gitignore for Expo/native build artifacts
- feat(magit): colorize diff header filenames in TUI status view
- fix(language-clojure): resolve lint config from nearest .clj-kondo in nested projects
- chore: wip changes to env_python, loop, prompt, compaction tests
- fix(gateway): unwedge stalled turns, drain queue, sync fs confinement
- fix(openai-codex): retry quota fetch after oauth rotation
- fix(openai-codex): honor explicit quota window duration
- docs(todo): rename gateway command to `vis gateway start` and refresh status
- fix(channel-tui): single space before footer chord hint
- fix(clojure): treat "default" repl id as sentinel
- style: format sources with zprint
- fix(companion): keep QR pairing stable while settings scroll
- fix(companion): make settings sheet dismissible and compact
- style(companion): capitalize shared UI module
- fix(companion): make settings full-screen and scrollable
- test(gateway): lock Tailscale preference for pairing QR
- fix(companion): keep gateway settings scrollable while scanning
- fix(companion): pin gateway settings until connection recovers
- fix(companion): explain gateway network failures
- style(companion): native iOS polish without yellow chrome
- style(companion): make settings feel native on iOS
- feat(sandbox): add pure-Python/JVM-bridge compat shims for the GraalPy sandbox
- style(companion): format ios app before TestFlight build
- feat(companion): consume canonical gateway feature surface
- feat(companion): rehydrate settled tool cards from turn trace
- chore(deps): bump tree-sitter-language-pack to 1.12.3-blockether.12
- feat(companion): local turn-completion notifications + restore app.json / build bump
- test(companion): jest-expo unit suite for streaming/markdown/gateway logic
- fix(companion): render streaming/unclosed markdown fences + graceful group/error handling
- fix(companion): resolve iOS white-screen crash from mismatched Expo native modules
- fix(companion): disable user script sandboxing on iOS app target
- release: update version files for v0.1.3, bump to next dev version

### Package changes

#### com.blockether/vis
- Revert "build(release): publish ONE canonical com.blockether/vis jar" (a1872194)
- build: publish ONE bundled com.blockether/vis jar instead of sibling packages (c2bde1c5)
- build(release): publish ONE canonical com.blockether/vis jar (8e6385f3)
- feat(attachments): paint vis_attach images inline in the TUI (d3fc1f1c)
- fix(shim-matplotlib): accept categorical (string) x/y on bar/barh (7896231b)
- ci(native): drop native-experiment.yml — no Intel/macos-13 build in the matrix (7b595c5a)
- fix(render): drop the 🖼 emoticon placeholder from :img nodes (fed01943)
- fix(language-surface): park run_tests outside the 30s native tool wall (60d096f3)
- refactor(editing)!: remove the ls tool — find_files/outline/rg supersede it (7aeef72a)
- docs(prompt): enforce full-output access + python/shell narrowing across shell, mcp, bridge fragments (990d9bc2)
- Merge remote-tracking branch 'origin/main' into ci/native-free-runners (b2d60bd9)
- ci(native): probe free macos-13 intel runner + gateway smoke test (c5b3cef8)
- chore(verify): ratchet boxed-math baseline to 0 (43f8b71d)
- fix(persist,ctx): keep realized non-lazy seqs in error :data instead of the {:vis/ref :expr} sentinel (d3c6ed7b)
- perf(boxed-math): eliminate the remaining 127 boxed-math warnings project-wide (f918dc90)
- ci(native): build macOS arm64 release on free macos-15 runner (5796db1d)
- ci(native): raise arm probe timeout to 240m, drop dead intel/linux probes (0a0fe93e)
- feat(config,search): YAML config tiers + :search :include-gitignored-paths overlay (#23) (8d47c25e)
- fix(provider): retry pre-response TTFT timeouts (b9d46872)
- feat(bench): add readable Vis transcripts (d8f8c588)
- perf(boxed-math): primitive leaves in asr, persistance-sqlite, shim-sqlite3, attachments (15d48cc1)
- perf(boxed-math): coerce primitive leaves in shim-pil, format, foundation-search, file-picker (44b68ad0)
- perf(shims,shell,channel-web,channel-telegram): eliminate boxed math in cold render/format paths (489c0b67)
- ci(native): add linux-x64 probe to native-experiment matrix (cf6fa27c)
- perf(build): restore -Os + interpreter-only GraalPy (accidentally reverted) (ee3ce58b)
- ci(native): trigger experiment on branch push (fc385eaf)
- ci(native): probe free macOS runners + env-tunable builder heap (22b22dba)
- fix(gateway): drain a message queued after Esc as soon as the cancelled turn unwinds (b4afb32d)
- feat(compaction): session_fold receipt carries saved-tokens note and op-card headline (f56fced4)
- fix(theme): add a ^double hint to rel-luminance to remove Math/abs reflection; baseline 1977->395 (a1433367)
- feat(loop): show saved-token counts on fold summary cards (5b21d983)
- docs(language-surface): document manual reload after editing source (no auto-reload) (321c48f2)
- refactor(loop): clarify fold card wording (saved ~tokens / utilization %) (f1473666)
- refactor(loop,extension): park the native tool wall during slow setup instead of startup budgets (7cd3e3e8)
- fix(gateway): clear remaining boxed-math warnings in state.clj and server.clj (9b655432)
- chore(deps): bump svar to 0.7.62 (Responses-API "completed" clean-stop fix) (91fb359d)
- fix(loop,gateway,language-surface): boxed-math cleanup + startup-aware native tool timeouts (8fee45ab)
- fix(loop): fail stuck native tool calls faster (98988948)
- fix(native): use glibc-compatible FFF (f0d135e6)
- fix(editing): clean boxed math and tighten hashline error data (f019e131)
- fix(tui): compact provider limit footer resets (c80cf071)
- fix(language-surface): name the lint target in the LINT_CODE headline (28f6f8a6)
- ci: cache docs site dependencies (a542387c)
- ci: run docs site on java 25 (b5fa21e9)
- ci: upgrade actions to node24 (e0ed7526)
- feat(cli): add `vis python` standalone interpreter exposing GraalPy sandbox + shims (1afcec09)
- feat(context): surface reclaimed tokens + live utilization in fold readouts (65cffcf7)
- ci: cache classpath dependencies (798dee3a)
- feat(shim-paramiko): add server-side API surface (ServerInterface/SFTPServer/…) (48d41c40)
- chore: ignore prompt regression outputs (958ab100)
- chore(lint): exclude generated Telemere vars (8b8cb098)
- feat(swe-bench): add GLM-5.2 effort parity evaluation (846328a4)
- fixup! fix(native): require tree-sitter platform artifact (12afc4aa)
- test: repair stale UI and editing contracts (8bf435e1)
- feat(eval): add provider-native reasoning effort (c415ef58)
- fix(native): require tree-sitter platform artifact (e039e4f0)
- feat(editing): strip echo diffs from python_execution stdout for patch/write/struct_patch (571b199f)
- perf(channel-tui): eliminate boxed-math in render pipeline (9c093753)
- docs(graalpython): document the two Python surfaces (sandbox vs project interpreter) (a4e00cd9)
- perf(loop): drop echo diff from patch/write results on model wire (8653e0c4)
- perf(editing): primitive-hint diff-preview helpers in editing/core.clj (6f879e1c)
- perf(tui): primitive-hint components.clj justify-line/justify-segs (507d832a)
- perf(tui): long-hint provider.clj copilot dialogs + card painters (0bbd7de6)
- feat(shim-pytest): pytest.main([paths]) discovers test files on disk (#19) (4755d28d)
- chore(graal): re-baseline boxed-math ratchet to 2079 (external loop fix +1) (690d36ed)
- fix(loop): key post-refresh 401 lag detection on recency, not token value (b6de8d56)
- feat(cat): mark non-contiguous slices with canonical ⋯ divider (7cc5740c)
- perf(tui): primitive-hint provider.clj + dialogs.clj leaf layout helpers (c05d7bec)
- refactor(tui): move column layout kernels into lanterna fork (vis.25) (e8bcb2da)
- chore: update python shims, docs, and tui channel (5444a1fc)
- perf(tui): primitive-hint dialog geometry producers to cut boxed math (e2ed742c)
- perf(tui): move column measurement into lanterna fork (vis.24), delegate primitives (ea6d17d7)
- perf(tui): primitive-hint render.clj input/geometry leaf helpers (296c13c5)
- perf(tui): primitive-hint dialogs.clj leaf layout helpers to cut boxed math (45da5d14)
- chore(graal): re-baseline boxed-math ratchet to 2270 (pre-existing drift; reflection now 0) (9a17a06a)
- fix(graal): add type hints to silence reflective calls + advertise sandbox shims (4d17b60a)
- Remove the leftovers (709c1451)
- feat(compaction): store fold summaries in cards; utilization retains only the current budget (eec7c974)
- refactor(sqlite): squash migrations V1..V10 into a single consolidated V1__schema.sql (c0898015)
- chore: sync workspace changes across core, extensions, and docs (9a68ff54)
- feat(compaction): merge fold ledger into utilization as one-line readout (c35868e8)
- feat(python-extensions): author LLM providers from Python (e370650e)
- feat(env-python): guard against GraalVM/Truffle version mismatch on --jvm (9aaf179c)
- chore: sync workspace changes across core, extensions, and docs (e410b355)
- perf(channel-tui,git): route footer git through gateway, drop dead client-side walks; sync cache TTL to poll (3e161cb8)
- fix(verify,reflection): make graal gate actually run + zero reflection warnings (001c99fe)
- fix(loop): treat post-refresh 401 responses as propagation delays rather than invalid credentials (473c0f9f)
- fix(loop): mark invalid OAuth credentials across the gateway to prevent repeated refreshes (f7a251b8)
- fix(clojure): self-heal nrepl eviction and gate test runner on repl liveness (8ee71a22)
- perf(build): shrink native image with -Os + interpreter-only GraalPy (46e006d4)
- fix(build,ci): build native image on every commit for all platforms (793b1ba1)
- feat(self-docs): add per-page blurbs to vis_docs listing (767f0c93)
- fix(loop): treat live thread interrupt as user cancel (#13) (aaae74f4)
- fix(gateway): converge auth-token rotation storm, graceful drain, DB-backed turn queue + auto-resume (c16a1134)
- chore(deps): bump com.blockether/svar 0.7.59 -> 0.7.60 (models.dev-backed catalog, slim overlays, canonical :resets-at-ms) (069da8fa)
- feat(gateway): multiplexed /v1/events — ONE SSE stream for many sessions (9594470c)
- perf(gateway/bus,repl-mgr): kill journal-scan churn + reap idle project REPLs (ee1109b5)
- feat(progress/web/tui): surface a live 'Vis is running: …' ticker for coarse activity (0e0280fc)
- fix(tui/shell): green the suite — resume duration bug + stale expectations (bccd7d22)
- perf(client/gateway/bridge): cut TUI typing lag + idle CPU/alloc (605d6639)
- perf(gateway/bus): adapt tailer polling to reduce idle CPU usage (17357e96)
- fix(gateway): reap orphaned event journals + JFR recordings; isolate draft store (9dddbc53)
- feat(magit): colorize diff header filenames in TUI status view (1dc58309)
- fix(language-clojure): resolve lint config from nearest .clj-kondo in nested projects (61f475f4)
- chore: wip changes to env_python, loop, prompt, compaction tests (c74adc11)
- fix(gateway): unwedge stalled turns, drain queue, sync fs confinement (3ff2d07b)
- docs(todo): rename gateway command to `vis gateway start` and refresh status (2144797e)
- style: format sources with zprint (e15b9a35)
- test(gateway): lock Tailscale preference for pairing QR (6660f83c)
- feat(sandbox): add pure-Python/JVM-bridge compat shims for the GraalPy sandbox (ce5af764)
- chore(deps): bump tree-sitter-language-pack to 1.12.3-blockether.12 (96a4f2c4)
- release: update version files for v0.1.3, bump to next dev version (0768f7c8)

#### com.blockether/vis-channel-telegram
- perf(boxed-math): eliminate the remaining 127 boxed-math warnings project-wide (f918dc90)
- perf(shims,shell,channel-web,channel-telegram): eliminate boxed math in cold render/format paths (489c0b67)
- style: format channel sources (605ed163)
- chore: sync workspace changes across core, extensions, and docs (9a68ff54)
- perf(channel-tui,git): route footer git through gateway, drop dead client-side walks; sync cache TTL to poll (3e161cb8)
- fix(verify,reflection): make graal gate actually run + zero reflection warnings (001c99fe)

#### com.blockether/vis-channel-tui
- perf(channel-tui): defer whole-bubble clipboard formatting to click time (#24) (7840d0b5)
- refactor(editing)!: remove the ls tool — find_files/outline/rg supersede it (7aeef72a)
- fix(channel-tui): stop streaming FULL-frame spin from :scroll identity churn (bd0c5c52)
- fix(transcript): keep bottom code-bg padding on expanded paste disclosure (ed37efde)
- fix(tui): compact provider limit footer resets (c80cf071)
- feat(context): surface reclaimed tokens + live utilization in fold readouts (65cffcf7)
- refactor(channel-tui): move box rule builders to lanterna (600386a8)
- refactor(channel-tui): reuse lanterna clamp and clear table boxed math (afd5ae56)
- fix(channel-tui): remove duplicate queued prompt echo (e5495522)
- fix(tui): improve project picker selection (31236707)
- refactor(channel-tui): hoist canonical ^long clamp into primitives, dedup call sites (98d4e62f)
- fix(channel-tui): eliminate all boxed-math warnings across the TUI (2697ef5a)
- test: repair stale UI and editing contracts (8bf435e1)
- feat(editing): strip echo diffs from python_execution stdout for patch/write/struct_patch (571b199f)
- perf(channel-tui): eliminate boxed-math in render pipeline (9c093753)
- fix(channel-tui): keep a send-during-cancel in the editor, never queued (c6227d9b)
- perf(tui): primitive-hint components.clj justify-line/justify-segs (507d832a)
- perf(tui): long-hint provider.clj copilot dialogs + card painters (0bbd7de6)
- refactor(channel-tui): delegate ANSI fold/slice to lanterna 3.1.5-vis.26 (48b24ac7)
- perf(tui): primitive-hint provider.clj + dialogs.clj leaf layout helpers (c05d7bec)
- chore: update python shims, docs, and tui channel (5444a1fc)
- perf(tui): primitive-hint dialog geometry producers to cut boxed math (e2ed742c)
- refactor(tui): collapse duplicate ellipsize into one lanterna-backed p/ellipsize (9082bf66)
- perf(tui): move column measurement into lanterna fork (vis.24), delegate primitives (ea6d17d7)
- perf(tui): primitive-hint render.clj input/geometry leaf helpers (296c13c5)
- perf(tui): primitive-hint dialogs.clj leaf layout helpers to cut boxed math (45da5d14)
- fix(graal): add type hints to silence reflective calls + advertise sandbox shims (4d17b60a)
- feat(compaction): merge fold ledger into utilization as one-line readout (c35868e8)
- feat(python-extensions): author LLM providers from Python (e370650e)
- feat(env-python): guard against GraalVM/Truffle version mismatch on --jvm (9aaf179c)
- chore: sync workspace changes across core, extensions, and docs (e410b355)
- perf(channel-tui,git): route footer git through gateway, drop dead client-side walks; sync cache TTL to poll (3e161cb8)
- fix(verify,reflection): make graal gate actually run + zero reflection warnings (001c99fe)
- fix(loop): treat post-refresh 401 responses as propagation delays rather than invalid credentials (473c0f9f)
- fix(clojure): self-heal nrepl eviction and gate test runner on repl liveness (8ee71a22)
- perf(channel-tui): throttle render-loop scroll-ease to stop streaming CPU spin (1bffb7e7)
- perf(channel-tui): input-text fast path + phase-tagged slow-frame logs (fc738374)
- feat(self-docs): add per-page blurbs to vis_docs listing (767f0c93)
- fix(gateway): converge auth-token rotation storm, graceful drain, DB-backed turn queue + auto-resume (c16a1134)
- feat(gateway): multiplexed /v1/events — ONE SSE stream for many sessions (9594470c)
- feat(progress/web/tui): surface a live 'Vis is running: …' ticker for coarse activity (0e0280fc)
- fix(tui/render-test): assert the real coalesced flush contract (0de6e6a3)
- fix(tui/shell): green the suite — resume duration bug + stale expectations (bccd7d22)
- perf(client/gateway/bridge): cut TUI typing lag + idle CPU/alloc (605d6639)
- feat(magit): colorize diff header filenames in TUI status view (1dc58309)
- fix(gateway): unwedge stalled turns, drain queue, sync fs confinement (3ff2d07b)
- fix(channel-tui): single space before footer chord hint (5cd3685f)
- style: format sources with zprint (e15b9a35)
- feat(sandbox): add pure-Python/JVM-bridge compat shims for the GraalPy sandbox (ce5af764)

#### com.blockether/vis-channel-web
- perf(shims,shell,channel-web,channel-telegram): eliminate boxed math in cold render/format paths (489c0b67)
- feat(context): surface reclaimed tokens + live utilization in fold readouts (65cffcf7)
- style: format channel sources (605ed163)
- fix(graal): add type hints to silence reflective calls + advertise sandbox shims (4d17b60a)
- feat(python-extensions): author LLM providers from Python (e370650e)
- chore: sync workspace changes across core, extensions, and docs (e410b355)
- perf(channel-tui,git): route footer git through gateway, drop dead client-side walks; sync cache TTL to poll (3e161cb8)
- fix(verify,reflection): make graal gate actually run + zero reflection warnings (001c99fe)
- fix(loop): treat live thread interrupt as user cancel (#13) (aaae74f4)
- fix(gateway): converge auth-token rotation storm, graceful drain, DB-backed turn queue + auto-resume (c16a1134)
- feat(progress/web/tui): surface a live 'Vis is running: …' ticker for coarse activity (0e0280fc)
- fix(tui/shell): green the suite — resume duration bug + stale expectations (bccd7d22)
- perf(client/gateway/bridge): cut TUI typing lag + idle CPU/alloc (605d6639)
- fix(gateway): unwedge stalled turns, drain queue, sync fs confinement (3ff2d07b)
- style: format sources with zprint (e15b9a35)
- feat(sandbox): add pure-Python/JVM-bridge compat shims for the GraalPy sandbox (ce5af764)

#### com.blockether/vis-foundation-bridge
- docs(prompt): enforce full-output access + python/shell narrowing across shell, mcp, bridge fragments (990d9bc2)
- perf(boxed-math): eliminate the remaining 127 boxed-math warnings project-wide (f918dc90)
- perf(channel-tui,git): route footer git through gateway, drop dead client-side walks; sync cache TTL to poll (3e161cb8)
- fix(verify,reflection): make graal gate actually run + zero reflection warnings (001c99fe)
- perf(client/gateway/bridge): cut TUI typing lag + idle CPU/alloc (605d6639)

#### com.blockether/vis-foundation-harness
- perf(boxed-math): eliminate the remaining 127 boxed-math warnings project-wide (f918dc90)

#### com.blockether/vis-foundation-mcp
- docs(prompt): enforce full-output access + python/shell narrowing across shell, mcp, bridge fragments (990d9bc2)
- perf(boxed-math): eliminate the remaining 127 boxed-math warnings project-wide (f918dc90)
- fix(verify,reflection): make graal gate actually run + zero reflection warnings (001c99fe)

#### com.blockether/vis-foundation-search
- perf(boxed-math): coerce primitive leaves in shim-pil, format, foundation-search, file-picker (44b68ad0)

#### com.blockether/vis-foundation-voice
- perf(boxed-math): eliminate the remaining 127 boxed-math warnings project-wide (f918dc90)
- perf(boxed-math): primitive leaves in asr, persistance-sqlite, shim-sqlite3, attachments (15d48cc1)
- perf(channel-tui,git): route footer git through gateway, drop dead client-side walks; sync cache TTL to poll (3e161cb8)
- fix(verify,reflection): make graal gate actually run + zero reflection warnings (001c99fe)

#### com.blockether/vis-language-clojure
- fix(language-surface): park run_tests outside the 30s native tool wall (60d096f3)
- perf(boxed-math): eliminate the remaining 127 boxed-math warnings project-wide (f918dc90)
- fix(language-clojure): :only matches fully-qualified var names and errors on no-match (1b897c6e)
- refactor(loop,extension): park the native tool wall during slow setup instead of startup budgets (7cd3e3e8)
- fix(loop,gateway,language-surface): boxed-math cleanup + startup-aware native tool timeouts (8fee45ab)
- fix(tui): compact provider limit footer resets (c80cf071)
- feat(context): surface reclaimed tokens + live utilization in fold readouts (65cffcf7)
- fix(clojure): autostart repl_eval with stale id and dir (212a660f)
- feat(python-extensions): author LLM providers from Python (e370650e)
- feat(env-python): guard against GraalVM/Truffle version mismatch on --jvm (9aaf179c)
- chore: sync workspace changes across core, extensions, and docs (e410b355)
- perf(channel-tui,git): route footer git through gateway, drop dead client-side walks; sync cache TTL to poll (3e161cb8)
- fix(verify,reflection): make graal gate actually run + zero reflection warnings (001c99fe)
- fix(clojure): self-heal nrepl eviction and gate test runner on repl liveness (8ee71a22)
- feat(self-docs): add per-page blurbs to vis_docs listing (767f0c93)
- fix(gateway): converge auth-token rotation storm, graceful drain, DB-backed turn queue + auto-resume (c16a1134)
- perf(gateway/bus,repl-mgr): kill journal-scan churn + reap idle project REPLs (ee1109b5)
- fix(language-clojure): resolve lint config from nearest .clj-kondo in nested projects (61f475f4)
- fix(gateway): unwedge stalled turns, drain queue, sync fs confinement (3ff2d07b)
- fix(clojure): treat "default" repl id as sentinel (a867ae48)
- style: format sources with zprint (e15b9a35)

#### com.blockether/vis-language-python
- feat(language-python): run_tests handler with graalpy (default) + project pytest backends (2d4b6670)

#### com.blockether/vis-language-typescript-bun
- perf(boxed-math): eliminate the remaining 127 boxed-math warnings project-wide (f918dc90)

#### com.blockether/vis-persistance-sqlite
- fix(persist,ctx): keep realized non-lazy seqs in error :data instead of the {:vis/ref :expr} sentinel (d3c6ed7b)
- perf(boxed-math): primitive leaves in asr, persistance-sqlite, shim-sqlite3, attachments (15d48cc1)
- style: format channel sources (605ed163)
- refactor(sqlite): squash migrations V1..V10 into a single consolidated V1__schema.sql (c0898015)
- chore: sync workspace changes across core, extensions, and docs (9a68ff54)
- feat(python-extensions): author LLM providers from Python (e370650e)
- feat(env-python): guard against GraalVM/Truffle version mismatch on --jvm (9aaf179c)
- chore: sync workspace changes across core, extensions, and docs (e410b355)
- perf(channel-tui,git): route footer git through gateway, drop dead client-side walks; sync cache TTL to poll (3e161cb8)
- fix(gateway): converge auth-token rotation storm, graceful drain, DB-backed turn queue + auto-resume (c16a1134)
- fix(gateway): unwedge stalled turns, drain queue, sync fs confinement (3ff2d07b)
- feat(sandbox): add pure-Python/JVM-bridge compat shims for the GraalPy sandbox (ce5af764)

#### com.blockether/vis-provider-anthropic
- perf(boxed-math): eliminate the remaining 127 boxed-math warnings project-wide (f918dc90)
- feat(context): surface reclaimed tokens + live utilization in fold readouts (65cffcf7)
- fix(verify,reflection): make graal gate actually run + zero reflection warnings (001c99fe)

#### com.blockether/vis-provider-github-copilot
- perf(boxed-math): eliminate the remaining 127 boxed-math warnings project-wide (f918dc90)
- fix(provider-github-copilot): subtract refresh margin on the refresh_in mint branch (#21) (8334a21b)
- fix(copilot): honor refresh_in to stop the 401 'IDE token expired' storm (#16) (39635a88)

#### com.blockether/vis-provider-openai-codex
- perf(boxed-math): eliminate the remaining 127 boxed-math warnings project-wide (f918dc90)
- feat(context): surface reclaimed tokens + live utilization in fold readouts (65cffcf7)
- fix(gateway): converge auth-token rotation storm, graceful drain, DB-backed turn queue + auto-resume (c16a1134)
- fix(openai-codex): retry quota fetch after oauth rotation (3bac7996)
- fix(openai-codex): honor explicit quota window duration (f64a1754)

#### com.blockether/vis-provider-zai
- perf(boxed-math): eliminate the remaining 127 boxed-math warnings project-wide (f918dc90)

### Fixed

- fix(openai-codex): use provider/enrich-models-fn to supply context windows for models absent from svar's catalog, including gpt-5.6-terra, instead of its 8192 default. Preserve known catalog values and explicit context configuration. Add gpt-5.6-terra to default models.

## [v0.1.3] - 2026-07-12

### Changed
- feat(sessions): owner + session-group folders across sqlite/gateway/tui
- feat(companion): live SSE tool-card streaming + native iOS TestFlight scaffolding
- fix(gateway): decode workspace kebab keys at the client boundary so added filesystem roots show
- feat(gateway): client-managed daemon self-reap + settings/models API
- refactor(companion): drop the clojure extension, rewrite the RN app
- style(channel-web): use --primary-fg for text on filled primary buttons
- fix(editing): treat non-positive expected_mtime as no staleness guard
- feat(language): full TypeScript/JavaScript/JSX/TSX support
- test(channel-tui): repair stale state-test setups against current code
- style(tui,web): bold dialog titles and use warmer modal colors
- fix(channel-tui): drop the attaching turn from the queued mirror
- chore(companion): trim web dependencies
- fix(gateway): route provider diagnostics through daemon
- feat(tui): colour the footer git/draft chips like sibling buttons
- feat(tui): async magit network verbs + C-x g chord on the footer git button
- bench: tolerate EDN sets and tags in preflight config parser
- test(python): close matplotlib contexts
- fix(gateway): extend native startup timeout
- feat(tui): magit dialog WIP, hint-bar fitting + F4 log fetch under a timeout
- fix(repl): make nREPL start truly synchronous + health-aware resources
- fix(tui): bound clipboard helpers with a hard deadline; table wrap via shared lanterna word-wrap
- fix(tui): stop the mid-stream scroll bounce on macOS trackpads
- fix(tui): wrap markdown table cells inside their columns
- fix(tui): sync session titles live across processes during streaming
- fix(workspace): fresh drafts can never delete HEAD files
- feat(workspace): /draft-fresh empty drafts + multi-TUI tab sync merge
- fix(gateway): synchronize queued turns across channels
- feat(gateway): canonical wire transcripts + turn traces across channels
- fix(editing): make rg scan phase and parallel sub-loops cancellable
- fix(editing): stop runaway rg CPU on cancelled gather
- fix(gateway): probe entry timeout
- chore(format): reformat foundation editing and language-surface
- fix(gateway): release listen socket before resource reap and exit daemon on stop
- feat(language-typescript-bun): refuse monorepo-root REPL with app-dir hint
- feat(gateway): kill session background resources on TUI close
- chore(deps): bump tree-sitter-language-pack to 1.12.3-blockether.10
- fix(language-surface): advertise dir/timeout_ms on repl_eval, dir/filter on run_tests
- feat(gateway): route interactive clients through daemon
- feat(language-typescript-bun): managed Bun REPL + bun test language pack
- release: update version files for v0.1.2, bump to next dev version

### Package changes

#### com.blockether/vis
- feat(sessions): owner + session-group folders across sqlite/gateway/tui (3eda3304)
- fix(gateway): decode workspace kebab keys at the client boundary so added filesystem roots show (404f4c91)
- feat(gateway): client-managed daemon self-reap + settings/models API (58cbac17)
- refactor(companion): drop the clojure extension, rewrite the RN app (b483c962)
- fix(editing): treat non-positive expected_mtime as no staleness guard (a97de2d7)
- feat(language): full TypeScript/JavaScript/JSX/TSX support (93272651)
- fix(gateway): route provider diagnostics through daemon (10021653)
- bench: tolerate EDN sets and tags in preflight config parser (4ebe1e57)
- test(python): close matplotlib contexts (7203812e)
- fix(gateway): extend native startup timeout (aacd1e6c)
- fix(repl): make nREPL start truly synchronous + health-aware resources (bb1ce93e)
- fix(workspace): fresh drafts can never delete HEAD files (d9e743a6)
- feat(workspace): /draft-fresh empty drafts + multi-TUI tab sync merge (a881e23e)
- fix(gateway): synchronize queued turns across channels (19d1721a)
- feat(gateway): canonical wire transcripts + turn traces across channels (3c56c0df)
- fix(editing): make rg scan phase and parallel sub-loops cancellable (16bed7e8)
- fix(editing): stop runaway rg CPU on cancelled gather (5163a878)
- fix(gateway): probe entry timeout (98934a52)
- chore(format): reformat foundation editing and language-surface (12f933ae)
- fix(gateway): release listen socket before resource reap and exit daemon on stop (80106799)
- feat(gateway): kill session background resources on TUI close (614ecf21)
- chore(deps): bump tree-sitter-language-pack to 1.12.3-blockether.10 (4758ddc8)
- fix(language-surface): advertise dir/timeout_ms on repl_eval, dir/filter on run_tests (ba850596)
- feat(gateway): route interactive clients through daemon (c23d8035)
- feat(language-typescript-bun): managed Bun REPL + bun test language pack (41b8d217)
- release: update version files for v0.1.2, bump to next dev version (5503af84)

#### com.blockether/vis-channel-tui
- feat(sessions): owner + session-group folders across sqlite/gateway/tui (3eda3304)
- test(channel-tui): repair stale state-test setups against current code (1b5c2a3f)
- style(tui,web): bold dialog titles and use warmer modal colors (63ea851b)
- fix(channel-tui): drop the attaching turn from the queued mirror (7b02d0db)
- fix(gateway): route provider diagnostics through daemon (10021653)
- feat(tui): colour the footer git/draft chips like sibling buttons (f50e23dc)
- feat(tui): async magit network verbs + C-x g chord on the footer git button (1c3aa843)
- feat(tui): magit dialog WIP, hint-bar fitting + F4 log fetch under a timeout (893fe04f)
- fix(tui): bound clipboard helpers with a hard deadline; table wrap via shared lanterna word-wrap (bdd63e32)
- fix(tui): stop the mid-stream scroll bounce on macOS trackpads (5c004898)
- fix(tui): wrap markdown table cells inside their columns (4fa8daf6)
- fix(tui): sync session titles live across processes during streaming (6ff45bfd)
- feat(workspace): /draft-fresh empty drafts + multi-TUI tab sync merge (a881e23e)
- fix(gateway): synchronize queued turns across channels (19d1721a)
- feat(gateway): canonical wire transcripts + turn traces across channels (3c56c0df)
- feat(gateway): route interactive clients through daemon (c23d8035)

#### com.blockether/vis-channel-web
- style(channel-web): use --primary-fg for text on filled primary buttons (0d4262fc)
- style(tui,web): bold dialog titles and use warmer modal colors (63ea851b)
- fix(gateway): route provider diagnostics through daemon (10021653)
- feat(gateway): canonical wire transcripts + turn traces across channels (3c56c0df)
- feat(gateway): route interactive clients through daemon (c23d8035)

#### com.blockether/vis-foundation-harness
- feat(gateway): route interactive clients through daemon (c23d8035)

#### com.blockether/vis-language-clojure
- feat(sessions): owner + session-group folders across sqlite/gateway/tui (3eda3304)
- fix(repl): make nREPL start truly synchronous + health-aware resources (bb1ce93e)
- feat(gateway): route interactive clients through daemon (c23d8035)

#### com.blockether/vis-language-typescript-bun
- feat(language): full TypeScript/JavaScript/JSX/TSX support (93272651)
- feat(language-typescript-bun): refuse monorepo-root REPL with app-dir hint (4722c8e9)
- feat(language-typescript-bun): managed Bun REPL + bun test language pack (41b8d217)

#### com.blockether/vis-persistance-sqlite
- feat(sessions): owner + session-group folders across sqlite/gateway/tui (3eda3304)
- feat(gateway): canonical wire transcripts + turn traces across channels (3c56c0df)

#### com.blockether/vis-provider-standard
- feat(gateway): route interactive clients through daemon (c23d8035)

#### com.blockether/vis-provider-zai
- feat(gateway): route interactive clients through daemon (c23d8035)

## [v0.1.2] - 2026-07-10

### Changed
- fix(release): auto-publish extension packages
- fix(editing): treat blank paths entry as "search everything"
- release: update version files for v0.1.1, bump to next dev version

### Package changes

#### com.blockether/vis
- fix(release): auto-publish extension packages (1408366a)
- fix(editing): treat blank paths entry as "search everything" (484fa5d9)
- release: update version files for v0.1.1, bump to next dev version (9d0764d8)

#### com.blockether/vis-provider-github-copilot
- fix(release): auto-publish extension packages (1408366a)

## [v0.1.1] - 2026-07-10

### Changed
- fix(release): publish all vis monorepo packages
- feat(providers): surface svar 0.7.56 models
- fix(editing): coerce stringified array in rg include/query/paths
- feat(provider-github-copilot): allow claude-sonnet-5 in policy models
- fix(prompt): render every prior answer in full in resume block
- feat: improve vis tool rendering and resources
- Fix markdown fence and comment rendering
- docs(agents): note commit message style
- fix(editing): accept rg include shorthand
- fix(transcript): render nested markdown fences
- fix(editing): delete directory trees
- test: fix full suite regressions
- Update senior SWE benchmark tooling
- refactor(tui): reuse active turn cleanup helper
- Fix TUI workspace root sync
- fix(tui): reconcile stale in-flight state
- fix(tui): clear stale cancelling state
- fix(loop): close GraalPy context on environment disposal
- fix(self-docs): string-key vis_docs payloads
- fix(clojure-test-runner): empty selectors run everything, not error
- feat(attachments): session-level introspection lister (P1)
- feat(resources): live-tail + paging in background-log viewers
- feat(attachments): add attachment storage offloading with a registry, pure selection logic and resolver
- feat(resources): view background logs in TUI + web
- fix(channel-web): space + chip styling for result summaries
- feat(attachments): session_fold collapses vision replay too
- fix(channel-web): harden renderProse against UI-spoofing HTML injection
- fix(web): strip vis-image fence in DB-restored history; drop comment profanity
- fix(tui): collapse same-file edit band to full path shown once
- feat(attachments): unify tool and user attachment storage in one session_attachment table
- refactor(attachments): use self-describing handle IDs and remove the read-back fallback
- feat(attachments): unify read-back across tool + user attachments
- test(loop): update synth oracle for symbol_rename as positional native tool
- feat(attachments): introspection read-back API + misc workspace changes
- feat(editing): promote symbol_rename back to a native tool
- test(attachments): lock down gather->virtual-thread sink conveyance
- clj-ext: format only on :write, not patch/struct_patch
- feat(attachments): $VIS_OUTBOX filesystem tap + rename :images -> :attachments
- feat(attachments): support generic artifact producers in vis_attach
- feat(attachments): V3 brings session_turn_attachment to V2 payload parity
- feat(attachments): connect iteration attachments to producers and readers
- refactor(mpl): capture produced images at their source and remove stdout-fence parsing
- feat(loop): replay generated figures to vision models on the wire
- feat(loop): capture matplotlib figure bytes into iteration attachments
- feat(persist): V2 session_iteration_attachment table + store/read
- tui(navigator): drop empty Modified column, rename Directory -> Dir

### Added
- Register GitHub Copilot Enterprise alongside Individual and Business. Use the same curated Claude catalog with dotted models.dev IDs and the native Anthropic /v1/messages API.
- Extension system with global registry, topo-sort, hot-reload
- `:ext/nudge-fn` for per-iteration system nudges from extensions
- `:ext/requires` for extension dependency declaration
- `:ext/version`, `:ext/author`, `:ext/license` metadata
- `register-global!`, `load-extension!`, `reload-extension!`
- `extensions/common/vis-foundation` package (read, list, grep, patch)
- mdBook documentation (current documentation: https://vis.blockether.com/)
- Iteration metadata stores active extensions (namespace + version)
- Apache-2.0 license

### Changed
- Default reasoning level: `:balanced` (was `:quick`)
- `create-env` -> `create-environment`
- `dispose-env!` -> `dispose-environment!`
- `vis!` -> `query!`
- `register-env-def!` removed (use extensions)
- Nudges moved from `loop/nudges.clj` to `loop/runtime/prompt.clj`
- `session/shared.clj` folded into `session/core.clj`

### Removed
- `var-diff` (dead code)
- `restore-var` references (never existed as callable tool)
- Scattered .md files (consolidated into `resources/docs/`)
- Remove the built-in repetition system_nudge and its repetition-warning, REPETITION_THRESHOLD and call-count state. Retain journal and cached-result information for detecting repeated work.

### Fixed
- Fix Copilot Claude 404 responses by appending /v1 to token-exchanged LLM base URLs with idempotent ensure-api-version. Cache the versioned URL while retaining the root host for model-policy calls. Apply to Individual, Business and Enterprise.
- `github-copilot-provider-id?` omitted `:github-copilot-enterprise`, so
  enterprise models were filtered out of the visible catalog mapping.

[Unreleased]: https://github.com/Blockether/vis/compare/v0.2.17...HEAD
[v0.2.17]: https://github.com/Blockether/vis/compare/v0.2.16...v0.2.17
[v0.2.16]: https://github.com/Blockether/vis/compare/v0.2.15...v0.2.16
[v0.2.15]: https://github.com/Blockether/vis/compare/v0.2.14...v0.2.15
[v0.2.14]: https://github.com/Blockether/vis/compare/v0.2.13...v0.2.14
[v0.2.13]: https://github.com/Blockether/vis/compare/v0.2.12...v0.2.13
[v0.2.12]: https://github.com/Blockether/vis/compare/v0.2.11...v0.2.12
[v0.2.11]: https://github.com/Blockether/vis/compare/v0.2.10...v0.2.11
[v0.2.10]: https://github.com/Blockether/vis/compare/v0.2.9...v0.2.10
[v0.2.9]: https://github.com/Blockether/vis/compare/v0.2.8...v0.2.9
[v0.2.8]: https://github.com/Blockether/vis/compare/v0.2.7...v0.2.8
[v0.2.7]: https://github.com/Blockether/vis/compare/v0.2.6...v0.2.7
[v0.2.6]: https://github.com/Blockether/vis/compare/v0.2.5...v0.2.6
[v0.2.5]: https://github.com/Blockether/vis/compare/v0.2.3...v0.2.5
[v0.2.3]: https://github.com/Blockether/vis/releases/tag/v0.2.3
[v0.1.58]: https://github.com/Blockether/vis/compare/v0.1.57...v0.1.58
[v0.1.57]: https://github.com/Blockether/vis/compare/v0.1.56...v0.1.57
[v0.1.56]: https://github.com/Blockether/vis/compare/v0.1.55...v0.1.56
[v0.1.1]: https://github.com/Blockether/vis/releases/tag/v0.1.1
[v0.1.2]: https://github.com/Blockether/vis/releases/tag/v0.1.2
[v0.1.3]: https://github.com/Blockether/vis/releases/tag/v0.1.3
[v0.1.4]: https://github.com/Blockether/vis/releases/tag/v0.1.4
[v0.1.5]: https://github.com/Blockether/vis/releases/tag/v0.1.5
[v0.1.6]: https://github.com/Blockether/vis/releases/tag/v0.1.6
[v0.1.7]: https://github.com/Blockether/vis/releases/tag/v0.1.7
[v0.1.8]: https://github.com/Blockether/vis/releases/tag/v0.1.8
[v0.1.9]: https://github.com/Blockether/vis/releases/tag/v0.1.9
[v0.1.10]: https://github.com/Blockether/vis/releases/tag/v0.1.10
[v0.1.11]: https://github.com/Blockether/vis/releases/tag/v0.1.11
[v0.1.12]: https://github.com/Blockether/vis/releases/tag/v0.1.12
[v0.1.13]: https://github.com/Blockether/vis/releases/tag/v0.1.13
[v0.1.14]: https://github.com/Blockether/vis/releases/tag/v0.1.14
[v0.1.20]: https://github.com/Blockether/vis/releases/tag/v0.1.20
[v0.1.21]: https://github.com/Blockether/vis/releases/tag/v0.1.21
[v0.1.22]: https://github.com/Blockether/vis/releases/tag/v0.1.22
[v0.1.23]: https://github.com/Blockether/vis/releases/tag/v0.1.23
[v0.1.24]: https://github.com/Blockether/vis/releases/tag/v0.1.24
[v0.1.25]: https://github.com/Blockether/vis/releases/tag/v0.1.25
[v0.1.26]: https://github.com/Blockether/vis/releases/tag/v0.1.26
[v0.1.27]: https://github.com/Blockether/vis/releases/tag/v0.1.27
[v0.1.28]: https://github.com/Blockether/vis/releases/tag/v0.1.28
[v0.1.31]: https://github.com/Blockether/vis/releases/tag/v0.1.31
[v0.1.32]: https://github.com/Blockether/vis/releases/tag/v0.1.32
[v0.1.33]: https://github.com/Blockether/vis/releases/tag/v0.1.33
[v0.1.34]: https://github.com/Blockether/vis/releases/tag/v0.1.34
[v0.1.35]: https://github.com/Blockether/vis/releases/tag/v0.1.35
[v0.1.37]: https://github.com/Blockether/vis/releases/tag/v0.1.37
[v0.1.38]: https://github.com/Blockether/vis/releases/tag/v0.1.38
[v0.1.39]: https://github.com/Blockether/vis/releases/tag/v0.1.39
[v0.1.40]: https://github.com/Blockether/vis/releases/tag/v0.1.40
[v0.1.41]: https://github.com/Blockether/vis/releases/tag/v0.1.41
[v0.1.43]: https://github.com/Blockether/vis/releases/tag/v0.1.43
[v0.1.44]: https://github.com/Blockether/vis/releases/tag/v0.1.44
[v0.1.45]: https://github.com/Blockether/vis/releases/tag/v0.1.45
[v0.1.46]: https://github.com/Blockether/vis/releases/tag/v0.1.46
[v0.1.47]: https://github.com/Blockether/vis/releases/tag/v0.1.47
