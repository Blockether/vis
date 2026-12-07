# Gateway differences

| Area | Difference | Reason |
| --- | --- | --- |
| Extension `contract-problems` service | The fault list stops at 10 schema errors. It does not add the upstream extra lines for the UTF-8 byte limits of a runtime package session or for extension package references. | The shared Rust schema validator caps its errors. The two extra rules are upstream code, not schema keywords. |
| Decision archive import without a model backend | After the length and digest checks, validation that needs the absent backend returns 503, type `error`, reason `unavailable`. The build does not publish an unvalidated model. | The previous Vis build has no separate no-backend release. Native and web `vis-micro` do not have a decision model runtime. |
| Browser turn execution | The browser uses one active provider and a bounded text history. Saved traces, forks and inline attachments use the shared store. The browser cannot restore live runtime state after worker loss. | Browser storage uses shared SQLite rows. The browser host does not expose the native coordinator. |
| Prompt cache keepalive | The native host requires measured cache use on the same model. It does not warm Responses or server-thread requests. The browser does not schedule warms. | The savings estimate charges for the full input but does not assume that uncached tokens can be saved. A server-owned prefix cannot be replayed as a standalone prompt, and the browser worker can stop before the timer fires. |
| Native prompt, context and usage | Confirmed access, host facts and Council scope are saved. The prompt shows the installed runtime and active host instructions. The usage byte estimate starts with `Agent name` and names the parts sent. | The recording has an unjailed session, the legacy prompt dialect of the default runtime, 18 in-process extensions and `svar` estimates. See [the field table](#native-prompt-replay-with-the-bound-attachment-shim). |
| Provider context check | Rust starts with a byte estimate. At 85% of the input limit or higher it prefers the direct Anthropic count, then the local tokenizer estimate, then the byte estimate. Request health identifies the Anthropic count as `anthropic-count-tokens`. | Svar starts with a tokenizer estimate and Vis does not save the count endpoint result in request health. Rust does not load the tokenizer for small requests and does not change billed usage. |
| Browser prompt and context | `/context` reports saved browser facts, not native access, environment or Council fields. `/prompt` inspects the actual browser prompt, including the text of an installed runtime package. `/usage` measures browser prompt parts. | The browser uses the same tokenizer and prompt inspection code. It does not have the native host instructions or checkout instructions. |
| Local browser operations | The browser does not start a jail. A `/cd` path needs a workspace, `/test` needs extension tests, `/net-probe` needs network filters, and `/reload` needs an approved extension relay. Without these services they return typed errors. Local run-block and file attachments still need host authority. | A separately approved runtime can evaluate a model tool over a leased socket or Worker port. See [browser compatibility](BROWSER-COMPAT.md#browser-micro-populated-replay). |
| Native MCP stdio hardening | Set `jail.mcp_stdio: true` in the global configuration to confine MCP stdio processes. The default uses process-group ownership without a filesystem jail, like the pinned gateway. | The operator can apply the workspace file policy and deny network access to stdio servers. The option does not change HTTP MCP. |
| Browser worker loss | The saved turn is marked interrupted. Its cancellation event is written separately; stopping a worker during recovery can leave that event absent. A pending queue stays held until the user resumes it. | The browser cannot restore an interrupted Fetch request. The event journal is separate from the generation-27 SQLite store. |
| Managed TUI discovery | Rust writes only the pinned JSON registry. The original Vis 0.8.14 engine writes EDN. | Both the unchanged 0.8.14 and 0.9.2 release launchers call the paired engine for `gateway tui`. The Rust engine reads JSON and gives the TUI its URL and token. Both released TUIs work with this launcher path. An original EDN-only engine cannot discover a Rust daemon. |
| Browser Input Views and parked turns | A remote runtime can ask for input while it evaluates a tool. Cancellation and disconnect close its form. The browser cannot resume the form or a parked runtime after worker loss. | A saved App View is not a live input producer. The native gateway has a separate admin-drain checkpoint path. |
| `vis-micro` edition | The gateway has no local inference, decision models, ASR or TTS. 18 exchanges in seven model sets have a fixed micro reply. See [micro absent-backend answers](#micro-absent-backend-answers). | User decision of 2026-12-06: this is the definition of `vis-micro`. The full `vis` edition matches the pinned recording. |
| Speech and voice without an inference backend | Model status and built-in voices are available. Model downloads, voice imports and synthesis still require an inference backend. Voice sample reads return 404. | `vis-micro`, native and web, does not have a speech runtime or installed model assets. |
| Full web inference | Batch Parakeet, Piper, Pocket, VibeVoice TTS and Laya INT8 run with pinned packs. GLiNER runs after the exact pinned ZIP is imported. In-page live voice uses Parakeet windows and Pocket Alba. Pocket can synthesize from imported clips. Remote voice, Qwen synthesis and VibeVoice ASR are not available. | See [browser compatibility](BROWSER-COMPAT.md#local-inference) for measured scope and typed replies. |
| Settings revision IDs | Revisions from different gateways can have different bytes for the same Settings rows. Replay compares valid revision IDs by identity within one run. | The recorded gateway hashes raw rows with function objects and process-local secret digests. Both gateways still reject stale revisions. |
| Custom provider authentication | A custom provider can omit its key at an explicit loopback IP. Other custom endpoints must supply a credential. | A loopback service can handle its own admission. The gateway does not assume an unkeyed remote endpoint is intended. |
| Browser metrics | The browser reports the shared default concurrency configuration and its own turn, event and lease counts. It cannot report native VM, process or environment-cache state. | The browser host has no native process or global turn coordinator. See [browser compatibility](BROWSER-COMPAT.md#local-inference). |
| Web Push delivery | Both web editions report push unavailable. The delivery test route returns `503 push-unavailable`. | A Service Worker can receive push without an app page, but subscription is not delivery. A VAPID send adds an Authorization header. Without CORS permission, Chrome and Firefox send only `OPTIONS`. WebKit sends the authenticated `POST`, but Fetch still hides the delivery result. The loopback fixture cannot observe acceptance or an expired subscription on any engine. A static Vis origin supplies neither a supported sender nor a durable background scheduler. |
| Heap metrics | Rust keeps the heap metric keys of the recorded gateway and reports zero. Replay reports the difference. | A Rust process has no managed heap. |
| Codex HTTP cache key | An `openai-codex` Responses request over HTTP also sends its `prompt_cache_key` as the `session-id` header. Pinned svar sends only the body field. | The ChatGPT backend keys its prompt cache on the header. With the body field alone, a live repeat read 0 cached tokens; with the header it read 43,008 of 43,294. |
| Provider SSE with invalid JSON | A nonempty data frame with invalid JSON ends the response as truncated. Pinned svar skips the frame. | A later terminal frame cannot make a partial response look complete. |
| Tool schema field strip | `strict` and `additionalProperties` leave a tool schema only where a schema keyword can stand. Pinned svar removes any key with that spelling, also a caller's property name. | A property name is not a schema keyword. Removing it sends a schema that does not describe the tool arguments. |
| Repeated provider ID | A configuration that repeats a provider ID keeps its first definition. Pinned Vis lists both entries and selects the first. | The second entry only offers models, and the request builder would serve them with the first entry's endpoint and style. |
| Cache write price without a catalog rate | A one-hour cache write without a `cache_write_1h` rate costs 2 times the input rate. A write with a TTL split and no write rate costs 1.25 times the input rate. Pinned svar keeps a per-model one-hour table and otherwise uses the five-minute rate. | These are the Anthropic multipliers, and svar's table holds the same values for the models it lists. The rule also prices a model that the table does not list. |
| Oversized tool arguments | Tool arguments above 4194304 bytes end the turn with code `tool_arguments_too_large`. Pinned svar has no bound. | The buffer cannot grow without a limit. A dropped tool call must not look like a reply without one. |
| SSE client count | The status counts a stream until its response closes. It does not keep a subscriber after the client disconnects. | The pinned Jetty transport can retain a closed subscriber until its next write. |
| SSE ready cursor | `tasks_seq` is the event cursor when the host reads the Task snapshot. It can differ from a recorded value if a turn publishes an event before the snapshot. | The Task rows and their cursor must describe the same snapshot. |
| SSE after a cancel request | A new stream can report no active turn before replaying its terminal event. | The Rust turn can stop and clear the live cursor before the next request opens a stream. The stream still replays the journal. |
| Attach control after a failed read | Reusing the failed attach ID returns 400. The recorded gateway returns 200 with a missing entry and clears its reserved slot. | The protocol tells clients to use a new ID after a failure. Rust discards the failed watch but keeps its ID watermark. |
| Attach control after disconnect | After the transport drops the stream, a control request can return 404 immediately. The transport of the recorded gateway can retain its stream until the next heartbeat. | Do not keep a dead watch alive to match transport timing. A client reopens attach after a disconnect. |
| Native delete journal | A local native deletion notifies live watches and discards the session journal without writing a delete record. The recorded gateway submits a delete record before it forgets the journal. Rust can receive a mirrored deletion, but a peer cannot get that record from this native delete path. | The native gateway admits one daemon per store. The independent probe saw synthetic sibling journal records reach a real socket, but did not find a supported second native publisher for the same store. Do not claim cross-process delete parity without that test. |
| Runtime source format | The host does not supply formatted source if the worker does not advertise `format_source`. The locked session package does not advertise this service. | The gateway does not select a formatter by runtime ID. |
| Idle session workers | The native gateway keeps the last used idle worker for 30 seconds by default. It restores saved state when the session next runs a block. | One idle worker bounds memory across sessions. An active worker is not subject to this limit. `VIS_ENV_IDLE_TTL_MS` changes the time limit. |
| Framed worker output | The gateway keeps up to 8 MiB and 2,048 output frames from one block. The package path of the recorded gateway keeps 64 KiB when the reply leaves inline stdout empty. | Keep all accepted frames from newer workers. Older workers stop at their own 64 KiB limit. Store raw stdout and bound the display and model text separately. |
| Stdout token estimates | The gateway uses the installed o200k tokenizer for stdout previews, or a conservative UTF-8 byte limit if the tokenizer is not available. Vis can also select another tokenizer for a known model. | Keep the 8,192 estimated-token ceiling without adding a release dependency. |
| Direct Web Push | The host uses direct TLS on port 443 with HTTP/1.1. It rejects non-public addresses and does not use a proxy or return the service response text. | A saved subscription can select the service. Limit where it can connect and do not return data that can contain credentials. |
| Workspace `/cd` | A command can move to a directory inside the current workspace. A link that resolves outside is refused. | The gateway does not let turn text grant a wider root to the next jailed worker. |
| Windows model shell | The `powershell` verb, the toggle label and the PowerShell 7 argv match Vis. A command does not start, because no Windows shell launcher exists. | The Windows release has no session runtime. See [the jail](subsystems/guest.md#windows-x64-copy-in-no-network). |
| Loose extension environment sources | Approved names can use the process environment, dotenv, or a literal. An explicit command or Keychain source is unset and does not fall back to the process environment. | The host does not yet have the pinned gateway's shared credential resolver for extension environment values. |
| `doctor` checks | The `system` section names the Rust gateway build in place of the runtime platform and memory lines of the previous Vis gateway. There is no `sandbox-deps` check. The `provider-env` check does not run `api_key_command`. Without a running gateway, the `providers` check compares with the configured providers, not the live picker fleet. | The gateway has no such platform. The sandbox shims belong to each runtime package, which the runtime-neutral gateway does not inspect. The doctor does not start a gateway or run credential commands. |
| Loose extension shell | A shell request accepts one approved program with literal arguments and optional output redirection. It does not accept pipelines, substitutions or command lists. | The host must identify the program before launch and uses the loose worker's jail rather than the session shell policy. |
| Extension SDK Bash | An extension shell with `is_jailed` false still runs in a jail. A loose worker shell uses the worker jail: its `allow_read_write` roots are the worker scratch and the declared read-write grants, not the session scratch. | Each Rust extension worker runs in an OS jail, and an unconfined child would leave that jail. The loose worker jail cannot write the session scratch. |
| JSON Schema | Some regular expression features and the IDN normalization of the previous Vis gateway are not available. See [validator limits](SCHEMA.md#limits). | The validator uses the regex automata engine already linked in the gateway and stays small and portable. |
| `-p` trace streams | `--full-trace-stream` and `--full-trace-json-stream` exit 2 with the unported error. | The previous Vis CLI prints frames of its in-process loop. The Rust CLI is a gateway client and has no such frames. A client would need a new frame contract on the event stream. |
| `-p --reasoning-effort` | The flag exits 2 with the unported error. | The previous Vis CLI runs the turn in its own process and gives the exact effort to the loop. The shared turn request (`turn_request` in the contract) has no field for an exact effort, only `reasoning_default`. A gateway client cannot send it until the contract has the field. |
| `-p --json` envelope | The envelope is the gateway turn record with `session_id`, and with `structured`, `structured_attempts` and `schema_errors` for `--json-schema`. Spend of correction turns does not add up. | The previous Vis CLI prints its in-process run result. The Rust CLI reads the result over HTTP. |
| `-p --trajectory` | The file is the gateway ATIF document of the session (`GET /v1/sessions/:sid/trajectory.json`). | The previous Vis CLI builds the document from its in-process run result. The gateway document has the same schema. |
| Embedded interpreter command | The root command that runs the bundled interpreter or passes words to `uv` exits 2 with the unported error. | Knowledge of one runtime lives in that runtime. The runtime package and the launcher own the interpreter. |
| `mcp serve` tool text | The tool description is a fixed text that names the runtime. | The runtime list of the gateway (`runtime_descriptor`) gives the tool name but not its description. |
| `mcp list` and `mcp get` | Both show the servers of the gateway. `list` refuses `--scope local` and `project`, and `get` always prints the user scope without environment and header values. | The gateway reads the files of its own workspace, which can differ from the current folder. Command output must not hold credentials. |
| MCP sign-in | A server without protected resource metadata (protocol 2025-03-26) cannot sign in. For a grant without a person, only a server of the user settings can read `auth.*_file` values. A tool call refused for scope names the scope but has no sign-in hint. A server whose grant without a person fails shows `needs_auth`, and the gateway tries the grant again at each reconcile (30 s). A saved Vis client secret of a project server is not read. An EC client key must hold its public key. | Not ported yet, except the file rules: a project file must not make the gateway read a local file or send the machine client secret to its server. |
| MCP client features | A sampling request gets its answer from the model of the calling turn. Vis lets its router pick a model for low cost. A server that refuses the sign-in stays signed out until a person acts or the definition changes; Vis tries again after 60 s. | The gateway has no cost router (`docs/subsystems/providers.md`). The registry has no clock and no health loop to retry a sign-in. |
| Legacy extension store | `extension sync` migrates old package links, but it does not start a package worker to check that each declared callback binds. `extension sync --dry-run` does not list old loose files, globs and links before the rows. | A bind check needs a package worker in the install path. The inventory is not ported yet. |
| Browser automation time zones | The browser gateway accepts only `UTC`, `GMT`, `Z` and fixed offsets in a cron trigger, and a blank zone is UTC. The native gateway follows Vis. | The browser boot module has a size budget, and a time zone database does not fit in it. |
| Turn stall watchdog | The engine does not stop a turn that stalls before the model with the `turn_stalled` code. An automation retries such a run once, as in Vis, but no turn gives that code yet. | The stall watchdog belongs to the engine port. |
| Generated skill and engine settings | There are no `skills_<sha256>` or `engines_<sha256>` settings. The `<app>_inline` and `<app>_session` settings are ported. | Skills: the gateway does not find skills and does not give them to the model. It only copies the skill folders of a package at install. A switch would change nothing. Engines: the gateway does not run the `activation` callback, so Auto and On cannot differ. It loads the extension workers for each configuration scope, not for each session, so it has no gate for an Off value of a group or a session. The `disabled` marker of an installed package already turns off all of its tools. |
| Router token checks | `router.tokens.is_check_context`, `context_limits` and `output_reserve` do not apply. The engine owns the context budget. `tokens.pricing` applies to the spend budget only. | The engine computes the context window from the catalog. |
| `mcp add` output | An HTTP server with headers prints the header names, not their values. `--client-secret` is refused. | Command output and the CLI must not hold credentials. |
| `extension install --sha256` | The Rust CLI accepts a reviewed digest for a local or HTTPS ustar archive. | A Rust addition; see [the CLI](CLI.md). |
| Browser store generation | The browser store stays at generation 27. | It is not shared with the previous Vis gateway. The native store writes generation 28. |
| Queued turn that cannot be saved | Rust refuses the turn with 503 `queue-unavailable` and the Vis text at all times. Vis gives this reply only while the gateway drains. At other times Vis keeps the turn in memory without a saved copy. | The Rust queue is durable. A queued turn without a saved copy is lost at the next restart, so Rust does not accept it. |
| Media path chips of a queued turn | Rust sniffs image, audio and video bytes, as Vis does. Vis also gives a chip for a file that has a media extension but holds a PDF, Word, gzip, ZIP or JSON Lines document. Rust gives no chip for such a file. | A file with a media extension and document bytes is rare. The chip is only a preview: the request text keeps the path. |
| Session title answer | Rust reads the JSON object and the loose object that the schema prompt shows: an unquoted key, single quotes and a trailing comma. The `svar` parser also repairs other shapes, for example an object that is not closed. Then Rust keeps the local title. | Rust does not include the `svar` parser. Vis also makes no format retry for a title, so a later turn tries again in both gateways. |

## Native replay on Vis `32ae27496`

The native all-set runs before and after the replay change have 811 matches,
19 differences and two unstaged exchanges in micro, and 827 matches, three
differences and two unstaged exchanges in full. Neither edition has an
unimplemented exchange. The [Golden table](COMPAT.md#golden) records 812
matches on gateway base `9e86d881`. The loose access settings set adds one
match in both editions. The full report on that base has 828 matches,
three differences and two unstaged exchanges. The OpenAPI replay matches
all 14 exchanges.

Earlier runs under load had tool, event, trace and transcript differences
when a cold confined worker missed its first reply deadline. An earlier
full run timed out on the 293 MB archive in `cover-decision-register`.
The final runs completed with no change to the replay deadlines.

On the shared prompt branch, native micro still matches 29 of 32 populated
turn exchanges, with no unimplemented exchanges. The full micro suite stays at
812 matches, 19 differences, no unimplemented exchanges and two unstaged
exchanges. The three prompt differences are not ignored:

| Exchange | Measured difference | Reason |
| --- | --- | --- |
| `/context` | `session_access.is_jailed` is `true`, not `false`; `changes_require` is `reload` in both. The native run now reports `macos`, the clock, project kind `single`, and a Council group with no pending replies. It does not report the recorded extension count of 18. | The worker runs in a jail. Rust records its confirmed access and host facts, not the in-process extension catalog of the recording. |
| `/prompt` | 2,823 instead of 5,276 characters (was 2,640). Both base messages have 2,133 characters. The tool context has 256 instead of 2,524; standing context has 430 instead of 615. | The recorded Foundation extension contributes 2,141 bytes. The installed runtime contributes 227 sandbox bytes instead of 332. The standing snapshot uses the runtime package format and the facts of this host. See [Prompt parts](PROMPT.md). |
| `/usage` | Both start with `Agent name` and report 30 provider input tokens at call 3. Rust has 10 estimate rows instead of 11. It reports 3 estimated tokens for `Agent name`, source `byte-estimate`, and no root inventory; the recording uses `svar-estimate` and three roots. | The installed host has no in-process Foundation row or equivalent root inventory. The estimate uses sent bytes and preserves the provider's measured count. It does not claim `svar` accounting. |

`/slashes` matches. The set stays outside `REQUIRED`.

## Browser replay on Vis `32ae27496`

Chromium 157 micro and full both match 29 exchanges, with three differences
and no unimplemented exchanges in `read-populated-turns`. The replies change:

| Exchange | Measured difference | Reason |
| --- | --- | --- |
| `/context` | The browser reports `session_env.host.type: browser`. It does not report `session_access` or `session_council`; the recording has both. | The browser does not prove a native jail or get a native Council group. |
| `/prompt` | 1,630 instead of 5,276 characters (was 289). The browser sends the 12-byte agent name and 1,246-byte common rules. Its standing message is 344 characters. | The remote runtime in this fixture has no package prompt text. The browser has no native Foundation extension or checkout context. An installed runtime package supplies its own text. |
| `/usage` | Both start with `Agent name` and report 30 provider input tokens. The browser reports eight estimate rows instead of 11. Its source is `byte-estimate`, without a root inventory. | The runtime and Foundation rows are not sent in this fixture. The browser does not perform native root checks or `svar` accounting. |

A separate installed-package turn checks the exact system message digests
against `/prompt` and checks the named `/usage` rows and measured tokens.

## Prompt replay on Vis 0.10.0

The `5cfd5c3e` fixture has the same prompt part lengths and usage counts
as `32ae27496`. Both native editions again record these values:

| Exchange | Native at `04f6fd11` plus shared prompt | Reference |
| --- | --- | --- |
| `/context` | `is_jailed: true`, `changes_require: reload`, clock, `macos`, project kind `single`, and a Council group with no pending replies | `is_jailed: false`, `changes_require: reload`, and 18 in-process extensions |
| `/prompt` | 2,823 characters: 2,133 base, 256 tool context, and 430 standing context | 5,276 characters: 2,133 base, 2,524 tool context, and 615 standing context |
| `/usage` | `Agent name` first; 10 estimate rows, no roots, `byte-estimate`; 30 measured tokens at call 3 | `Agent name` first; 11 estimate rows, three roots, `svar-estimate`; 30 measured tokens at call 3 |

The installed runtime still supplies 227 normalized sandbox bytes instead
of 332. The in-process Foundation row of 2,141 bytes is absent. The native standing
part has 383 normalized bytes instead of 591. The jail, runtime package,
Foundation, and accounting differences above still apply.

Chromium 157 sees the same three differences in micro and full
(`29 match / 3 diff / 0 unimplemented` in each). The browser reports
`session_env.host.type: browser` and has no native access or Council group.
Its prompt has 1,630 characters: a 1,284-character system message and a
344-character standing message. The remote runtime supplies no rules for
this fixture. Usage has eight named rows, `Agent name` first with three
estimated tokens, 30 measured tokens, and no root inventory. The estimate
source is `byte-estimate`. The browser does not claim `svar` accounting.

Both native editions also match 29 of 32 populated turn exchanges. The
full native reports have 812 matches, 19 differences in micro, and 828
matches, three differences in full. Each has no unimplemented exchanges
and two unstaged exchanges. `read-populated-turns` stays outside `REQUIRED`.

## Native prompt replay with admitted guides

On Vis `5cfd5c3e`, both native editions match 29 of 32 populated turn
exchanges. The all-set sweeps have 812 matches and 19 differences in
micro, and 828 matches and three differences in full. Each has no
unimplemented exchanges and two unstaged exchanges. The `/slashes`
requests match. `read-populated-turns` stays outside `REQUIRED`.

| Exchange | Native result | Pinned result and reason |
| --- | --- | --- |
| `/context` | `is_jailed: true`, `changes_require: reload`, the macOS and project digest, and a Council group | The recording has `is_jailed: false` and 18 in-process extensions. The native reply records the jail and the admitted host, not the in-process catalog of the recording. |
| `/prompt` | 3,972 characters: 2,133 base, 1,405 tool context, and 430 standing context | The recording has 5,276 characters (2,133, 2,524, and 615). The gateway reports the available guides; it does not report guest calls that only the recorded host has. The runtime package and standing fields also differ. |
| `/usage` | 12 named estimate rows, no root inventory, `byte-estimate`, and 30 measured tokens at call 3 | The recording has 11 rows, three roots and `svar-estimate`; 30 measured tokens match. The two Foundation rows identify the common and role text the gateway sent. The byte estimate does not include disk-only guidance or claim Svar token counts. |

A native integration turn separately checks the linked and extension
project indexes, the scope toggles, and the matching usage labels. It does
not include these indexes in the replay fixture when the session has no
admitted roots.

Chromium 157 micro and full also match 29 of 32 populated turn
exchanges; neither has an unimplemented exchange. The recorded native
access is absent, the inspected prompt has 1,630 characters, and usage
still uses the browser estimate. The remote runtime in this fixture does
not supply the installed native guides. An installed browser runtime can
supply its own prompt parts.

## Native prompt replay with the bound attachment shim

On Vis `5cfd5c3e`, native micro at `8ae04454` matches 29 of 32 populated
turn exchanges. Each remaining field has a reason below. No field is
masked. The changes since the previous section:

- The session worker binds `session.show_attachment`. The sandbox part
  now has the recorded 332 bytes.
- `/context` and the standing context show the workspace as `~/workspace`.
- `/usage` health has `roots`, `root_count` and `estimated_root_count`.
  It does not have `prompt_cache`; that status stays in turn utilization.

| Exchange | Field | Native | Pinned | Reason |
| --- | --- | --- | --- | --- |
| `/context` | `session_access.is_jailed` | `true` | `false` | The recording config has no `jail.enabled`, so the pinned worker runs without a jail. A Rust session worker does not start without the OS jail (`filesystem_policy`). |
| `/context` | `session_env.extensions.active_count` | 0 | 18 | The pinned count is its in-process extensions: six Foundation and twelve provider namespaces. The Rust host has no in-process extensions. It counts active packages only. |
| `/prompt` | Built-in tools and rules | 1,388 bytes | 2,141 bytes | The pinned Bash and Council text is the legacy dialect of the default runtime in the recorded host. The host selects it with a maintenance hook. The locked package of that runtime (0.5.58, and 0.5.63 at Vis 0.10.1) has no `session.presentation` guides. The gateway does not copy runtime text, so it shows its runtime-neutral role guides. |
| `/prompt` | Session and environment context | 444 bytes | 615 bytes | The pinned text uses the same legacy dialect (its `context-header` hook). Rust uses the JSON snapshot. The values also differ as in `/context`. |
| `/usage` | `roots` | 0 roots | `~/`, `/`, and the session scratch | An unjailed pinned worker can read the host roots. The Rust worker has no grant outside the workspace and its scratch. |
| `/usage` | `token_count_source` and estimates | `byte-estimate` | `svar-estimate` | The Rust estimate does not claim `svar` counts. The 30 measured provider tokens match. |

The 2,133-byte base message and the 332-byte sandbox part match. To remove
the two prompt rows, the default runtime package must publish the guides and the
context format in `session.presentation`. That needs a runtime release and
a Vis pin change.

## Anthropic prompt request

The loopback capture in [the provider fixtures](../tests/providers/README.md)
compares the first request for the turn model. Both gateways send the same
common rules and tool definitions, `auto` tool choice, and a new Messages
thread. Both send the system blocks in this order: base, project, tools and
standing context. The same two `ephemeral` marks have a `1h` TTL: on the
last shared system block (tools context), and on the user message. The
standing block has no mark.

The native project block has the native workspace path. The tools and
standing blocks describe the services and facts of the native host, not
those of the recorded host. The pinned gateway puts a per-turn context header before
the user text. Rust sends the user text alone in this first request. The
comparison checks the user text and the cache mark on that block, not the
presence of the recorded header.

## Micro absent-backend answers

`vis-micro` is the gateway without local inference, decision models, ASR and
TTS. The full `vis` edition matches the pinned recording for all exchanges
below (`REQUIRED-FULL`, with `bin/stage-inference`, the model packs and the
offline trainer). On `vis-micro`, the replay compares each exchange with the
exact reply in `tests/golden/REQUIRED-MICRO` and reports it as *micro absent
backend*, not as a match or a difference. The micro gate requires these
replies. A refusal has no ID, so a later request in the same set uses the
unbound placeholder.

| Set | Exchange | Micro reply | Pinned reply |
| --- | --- | --- | --- |
| `cover-decision-local` | 1 `POST /v1/systemone` | 409 `model-not-installed` | 200 with the Laya answer |
| `cover-decision-register` | 1 `POST /v1/decisions/models` | 503 `unavailable` after the length and digest checks | 201 `installed: true` |
| `cover-decision-register` | 2 `PUT /v1/decisions/aliases/golden` | 400 `invalid-alias`: no model reference was returned | 200 with the alias |
| `cover-decision-training` | 1 `POST /v1/decisions/training/jobs` | 503 `training-unavailable` | 202 `running` |
| `cover-decision-training` | 2 `DELETE /v1/decisions/training/jobs/{job}` | 404 `unknown-job` | 202 `cancelling` |
| `cover-media-local` | 2 `POST /v1/speech`, 4 `POST /v1/sessions/{id}/speech` | 400 `unknown-engine` for `piper-local`, `engines: []` | 202 job receipt |
| `cover-media-local` | 3 `POST /v1/voice`, 5 `POST /v1/sessions/{id}/voice` | 400 `unknown-engine` for `parakeet-local`, `engines: []` | 202 job receipt |
| `cover-media-models` | 1 `POST /v1/speech/model`, 2 `POST /v1/voice/model` | 200 `status: failed`, `reason: not-in-this-edition` | 200 `status: ready` |
| `cover-speech-voices` | 2 `POST /v1/speech/voices` | 400 `unknown-engine` for `pocket-tts-local` | 201 imported clip |
| `cover-speech-voices` | 3, 4 `PATCH /v1/speech/voices/{voice}` | 400 `unknown-engine` for `pocket-tts-local` | 400 `invalid-request`, then 200 clip |
| `cover-speech-voices` | 5, 6 `DELETE /v1/speech/voices/...` | 400 `unknown-engine` for `pocket-tts-local` | 404 missing clip, then 200 |
| `cover-voice-live` | 2 `POST /v1/sessions/{id}/voice/live` | 425 `engines_not_ready` | 201 lease with capabilities |
| `cover-voice-live` | 3 `DELETE /v1/sessions/{id}/voice/live/{voice}` | 404 `voice-not-found` | 200 |

The micro capability replies in `clients`, `health` and both gateway read
sets report voice and speech as `unavailable`, reason `not-in-this-edition`.
The other exchanges in these sets, for example the session creates and the
first voice import refusal, match the recording in both editions.

To change a micro reply, run the micro replay with `VIS_GOLDEN_ACTUAL` set
to a new file. The tool writes each normalized reply as one JSON line.
Copy the changed reply to `REQUIRED-MICRO` and update this table.

## Ordered SDK differences on Vis 0.10.1

The ordered comparator reports the first different field for each capture.
Its totals include differences in the test setup. It does not normalize or
hide those fields. At Vis `15dbfac6` the tracked plans give 160 match,
35 diff and 11 blocked. Each diff has one row in the two tables below. The
11 blocked captures are in the completed turn, project overview and
workspace root plans. These plans have no `protocol` value, so the gateway
refuses their setup requests with HTTP 426. The fixture ID is
the route and the 1-based capture index in
`contract/fixtures/sdk-exchanges.json.parts`.

| Capture | Reason not to change the gateway for this difference |
| --- | --- |
| `GET /openapi.json` #1 | The capture replaces a ticket pattern in the schema with `ticket=redacted`. The live schema must describe signed links, not require that literal. |
| `GET /v1/capabilities` #1 | The capture lists the recorder's advertised address. The replay starts an isolated gateway on its own loopback port. |
| `GET /v1/runtimes` #1; `GET /v1/sessions/:sid/prompt` #1 | The capture supplies a synthetic runtime named `Sample`. The installed replay package is not that descriptor. The prompt request selects `runtime=sample`; a real host must not claim to inspect an unavailable runtime. |
| `GET /v1/sessions/:sid/model` #1; `PATCH /v1/sessions/:sid/model` #1 | The recorded default model is `glm-5.3-flash`. The test deliberately sets a loopback model to avoid a remote provider. |
| `POST /v1/sessions/:sid/fs/actions/stat` #1 | The replay creates an isolated file. Its modification time is not the capture time. |
| `POST /v1/sessions/:sid/bash` #1; `GET /v1/sessions/:sid/bash/:bash-id/log` #1 | The recorder returns a synthetic task without an exit or duration. The real bounded command can finish before the next request. The score still includes both differences. |
| `GET /v1/sessions/:sid/bash/:bash-id` #1; `GET /v1/sessions/:sid/bash` #1 | The reference path is under the recorder's test log directory. The jailed replay owns its own log location. This does not establish parity for the other Bash fields. |

The rows below give the first differing field of each other capture. "Setup"
means that the capture holds state that the recorder made below the HTTP
layer and that the plan cannot make. "Open" means that a client could see
the difference and that the gateway may need a change.

| Capture | Recorded value | Class and reason |
| --- | --- | --- |
| `POST /v1/admin/stop` #1; `DELETE /v1/clients/:cid` #1 | `client_registrations_total: 0` | Setup. The plan registers a lease before these requests, so the live total is 1. The recorder kept no registration counter. |
| `POST /v1/clients` #1 | `extensions.stage: "idle"` | Setup. The pinned server starts at `idle` and reports `ready` after extension startup. The recorder did not run the server startup. |
| `PATCH /v1/router` #1 | `default_model: null` | Setup. The replay configures the loopback model as the default to avoid a remote provider. |
| `POST /v1/devices` #1; `GET /v1/devices` #1 | `push.apns.environment: null` | Setup. The pinned push code always reports `production` or `sandbox`. The recorder replaced the push configuration. The gateway follows the pinned code. |
| `GET /healthz` #1 | `db: null` | Setup. The replay starts the gateway with its own `--db` file. |
| `GET /metrics` #1 | `env_memory_pressure: true` | Host. The recording host was under memory pressure. |
| `POST /v1/extensions/reload` #1 | `scopes: []` | Host. The replay installs the locked runtime packages. The recorder had no global extension scope. |
| `GET /docs/*path` #1 | search index with 823 pages | Setup. The recording is older than the pinned manual. The pinned manual has 844 pages and the first difference is at page 671. The pin adds the attachment sections of the sessions API page and the runtime manual pages. It removes no page. The gateway serves the pinned manual. |
| `POST /v1/projects/actions/ensure` #1 | the recorder's temporary folder name | Host. The project name is the folder name of the workspace. |
| `PATCH /v1/projects/:pid` #1 | `position: 1` | Setup. The recorder had another project before this one. The plan makes one project. |
| `PUT /v1/sessions/:sid/group` #1; `GET /v1/sessions/:sid` #1; `PATCH /v1/sessions/:sid` #1 | `answer_count: 1` | Setup. The recorder seeded a completed answer. The plan runs no scripted turn. |
| `GET /v1/sessions/:sid/context` #1 | recorder host, clock and project kind | Host. `session_env` names the host, the clock and the project facts of the machine that runs the gateway. |
| `GET /v1/sessions/:sid/slashes` #1 | command 10 of the recorder's catalog | Host. The slash list comes from the installed runtime package and the extension catalog. |
| `POST /v1/sessions/:sid/fs/actions/open` #1 | `is_open: true` | Setup. The recorder replaced the host open operation. The replay does not start a desktop app, and the gateway refuses with HTTP 400. |
| `POST /v1/sessions/actions/import` #1 | `workspace.root: "/fixture/work"` | Setup. The snapshot carries the recorder's own workspace path. The replay cannot map that path to its workspace. |
| `GET /v1/settings` #1 | skill toggles from the recording host | Host. The fourth group lists the skills installed on the recording host. |
| `PATCH /v1/settings` #1 | `applies: "next_turn"` for the fixture app toggle | Setup. The toggle comes from an extension app that the recorder installed. |
| `POST /v1/settings/:id/preview` #1 | `is_played: false` for the setting `fixture` | Setup. The recorder registered a test setting with a preview. The pinned gateway also answers 404 for a setting without a preview. |
| `POST /v1/sessions/:sid/bash/:bash-id/input` #1; `POST /v1/sessions/:sid/bash/:bash-id/stop` #1 | `attach: null` | Setup. The recorder returns a synthetic task. The running task exposes its own attach metadata. |

## Ordered SDK captures without a plan

These references use the route and one-based index in the pinned SDK recording.
The headings name the state that a plan must prepare. They do not mean the
route requires a live service or that the Rust result is known. A plan must
replay the recorded request and bind its live handles before it can count.

### Activity history and captured workspace file

- `GET /v1/sessions/:sid/activity/:aid` #1
- `GET /v1/sessions/:sid/activity/:aid/export` #1
- `GET /v1/sessions/:sid/fs/file/content` #1

### Council activation, membership or disabled setting

- `GET /v1/sessions/:sid/council` #1
- `GET /v1/sessions/:sid/council/entries/:entry-id` #1
- `POST /v1/sessions/:sid/council/changed` #1
- `POST /v1/sessions/:sid/council/entries` #1
- `POST /v1/sessions/:sid/council/wake` #1

### Decision archive, registry and alias state

- `GET /v1/decisions/aliases/:alias` #1
- `GET /v1/decisions/models` #1
- `GET /v1/decisions/models/:model-ref` #1
- `POST /v1/decisions/models` #1
- `PUT /v1/decisions/aliases/:alias` #1

### Installed fixture extension and matching binding

- `POST /v1/sessions/:sid/keybindings/run` #1

### Isolated Git worktree with main and feature branches

- `PATCH /v1/sessions/:sid/workspace/branch` #1
- `PATCH /v1/sessions/:sid/workspace/branch` #2

### Launch code and independent bearer token binding

- `POST /v1/web/launches` #1
- `POST /v1/web/launches/redeem` #1

### Offline decision trainer and active job

- `DELETE /v1/decisions/training/jobs/:job-id` #1
- `GET /v1/decisions/training/jobs/:job-id` #1
- `POST /v1/decisions/training/jobs` #1

### Pending client call and attachment scope

- `POST /v1/sessions/:sid/client-calls/:call_id/activity` #1
- `POST /v1/sessions/:sid/client-calls/:call_id/result` #1
- `POST /v1/sessions/:sid/client-calls/:call_id/result` #2

### Pending validation from a concurrent View request

- `POST /v1/apps/:view-id/validated` #1
- `POST /v1/sessions/:sid/views/live/:view-id/validated` #1

### Pinned provider catalog and local provider state

- `DELETE /v1/providers/:provider-id` #1
- `GET /v1/models` #1
- `GET /v1/providers/:provider-id/models` #1
- `GET /v1/providers/:provider-id/status` #1
- `GET /v1/router` #1
- `POST /v1/providers` #1

### Push configuration from the recording host

- `POST /v1/devices/actions/test` #1

### Queued or completed turn, trace or pending client call

- `DELETE /v1/sessions/:sid/turns/:tid` #1
- `GET /v1/sessions/:sid/turns/:tid` #2
- `GET /v1/sessions/:sid/turns/:tid` #3
- `GET /v1/sessions/:sid/turns/:tid/trace` #1
- `PATCH /v1/sessions/:sid/turns/:tid` #1
- `POST /v1/sessions/:sid/turns` #1
- `POST /v1/sessions/:sid/turns` #2
- `POST /v1/sessions/:sid/turns/:tid/cancel` #1
- `POST /v1/sessions/:sid/turns/:tid/cancel` #2

### Recorded MCP tool response from a mock transport

- `POST /v1/mcp/servers/actions/test` #1

### Recording-only sample runtime and snapshot state

- `POST /v1/sessions` #1

### Running or retained native task and output log

- `GET /v1/sessions/:sid/tasks` #1
- `GET /v1/sessions/:sid/tasks/:task-id` #1
- `GET /v1/sessions/:sid/tasks/:task-id/log` #1
- `POST /v1/sessions/:sid/tasks/:task-id/acknowledge` #1
- `POST /v1/sessions/:sid/tasks/:task-id/cancel` #1

### SSE subscription open before signal publication

- `GET /v1/events` #1

### Saved answer, read cursor or completed fork cut

- `GET /v1/sessions/:sid/alert` #1
- `GET /v1/sessions/:sid/forks` #1
- `GET /v1/sessions/:sid/usage` #1
- `PUT /v1/sessions/:sid/read` #1

### Scripted MCP auth callback state

- `POST /v1/mcp/servers/:name/auth/cancel` #1
- `POST /v1/mcp/servers/:name/auth/complete` #1
- `POST /v1/mcp/servers/:name/auth/poll` #1
- `POST /v1/mcp/servers/:name/auth/start` #1

### Scripted model reply and usage for the recorded model

- `POST /v1/systemone` #1

### Scripted provider auth and account state

- `GET /v1/providers/:provider-id/limits` #1
- `POST /v1/providers/:provider-id/auth/cancel` #1
- `POST /v1/providers/:provider-id/auth/complete` #1
- `POST /v1/providers/:provider-id/auth/poll` #1
- `POST /v1/providers/:provider-id/auth/start` #1
- `POST /v1/providers/:provider-id/logout` #1
- `POST /v1/providers/:provider-id/reset-credits/consume` #1

### Seeded transcript, project or search index

- `GET /v1/sessions/actions/search` #1

### Speech host, jobs and voice state

- `DELETE /v1/sessions/:sid/speech/jobs/:job-id` #1
- `DELETE /v1/sessions/:sid/voice/jobs/:job-id` #1
- `DELETE /v1/sessions/:sid/voice/live/:vid` #1
- `DELETE /v1/speech/jobs/:job-id` #1
- `DELETE /v1/speech/voices/:voice-id` #1
- `DELETE /v1/voice/jobs/:job-id` #1
- `GET /v1/sessions/:sid/speech/jobs/:job-id` #1
- `GET /v1/sessions/:sid/speech/jobs/:job-id/audio` #1
- `GET /v1/sessions/:sid/speech/jobs/:job-id/audio` #2
- `GET /v1/sessions/:sid/speech/jobs/:job-id/events` #1
- `GET /v1/sessions/:sid/voice/jobs/:job-id` #1
- `GET /v1/sessions/:sid/voice/jobs/:job-id/events` #1
- `GET /v1/sessions/:sid/voice/live/:vid` #1
- `GET /v1/sessions/:sid/voice/live/:vid/media` #1
- `GET /v1/speech/jobs/:job-id` #1
- `GET /v1/speech/jobs/:job-id/audio` #1
- `GET /v1/speech/jobs/:job-id/audio` #2
- `GET /v1/speech/jobs/:job-id/events` #1
- `GET /v1/speech/model` #1
- `GET /v1/speech/voices` #1
- `GET /v1/speech/voices/:voice-id/sample` #1
- `GET /v1/voice/jobs/:job-id` #1
- `GET /v1/voice/jobs/:job-id/events` #1
- `GET /v1/voice/live/capabilities` #1
- `GET /v1/voice/model` #1
- `PATCH /v1/speech/voices/:voice-id` #1
- `POST /v1/sessions/:sid/speech` #1
- `POST /v1/sessions/:sid/voice` #1
- `POST /v1/sessions/:sid/voice/live` #1
- `POST /v1/speech` #1
- `POST /v1/speech` #2
- `POST /v1/speech/model` #1
- `POST /v1/speech/voices` #1
- `POST /v1/voice` #1
- `POST /v1/voice/model` #1

### Subagent roster, pending requests and scripted routing

- `GET /v1/sessions/:sid/agents/:child-id/timeline` #1
- `POST /v1/sessions/:sid/agents` #1
- `POST /v1/sessions/:sid/agents/answer` #1
- `POST /v1/sessions/:sid/agents/deny` #1
- `POST /v1/sessions/:sid/agents/extend` #1
- `POST /v1/sessions/:sid/agents/grant` #1
- `POST /v1/sessions/:sid/agents/route` #1
- `POST /v1/sessions/:sid/agents/run` #1

### Three seeded sessions, active turn and weak ETag

- `GET /v1/sessions` #1
- `GET /v1/sessions` #2

### Turn or iteration attachment state and signed link

- `GET /v1/sessions/:sid/iterations/:iid/attachments/:idx` #1
- `GET /v1/sessions/:sid/iterations/:iid/attachments/:idx/link` #1
- `GET /v1/sessions/:sid/turns/:tid/attachments` #1
- `GET /v1/sessions/:sid/turns/:tid/attachments/:aid` #1
- `GET /v1/sessions/:sid/turns/:tid/attachments/:aid/link` #1
- `PUT /v1/sessions/:sid/iterations/:iid/attachments/:idx/agent-note` #1
