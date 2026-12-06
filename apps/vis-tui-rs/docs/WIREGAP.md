# Rust TUI wire audit

This audit lists the 125 HTTP operations and 49 SSE event types in [WIRE.md](WIRE.md).
The Clojure paths start at `apps/vis-tui/src/com/blockether/vis/tui/`. Rust
paths are in `crates/vis-tui-wire/src/` except `ingress.rs` (`crates/vis-tui/src/state/`)
and `network.rs` (`crates/vis-tui/src/`). Shared query and body schemas are linked
by route in WIRE.md. This table records the client behavior, not a second schema.
**Transport only** means the Rust operation has no production UI caller for that use.
A listed call site is not proof of interactive parity.

## Cutover gates

- Decide whether to remove the artifact revision action or add the missing
  gateway write and its schema. The reference client constructs the request,
  but the gateway in this checkout cannot accept it.
- Wire the transport-only methods into their reference UI paths and verify the
  remaining differences below. Do not treat this audit as a cutover pass.

## Shared HTTP behavior

`client.clj` uses `gw-send!`: a selected URL/token or the local launcher gives it a
single target. The Rust client uses `Client::request` in `client.rs` with the same
protocol/version headers and sends the token in both `Authorization: Bearer` and
`X-Vis-Gateway-Secret`. Only the launcher-managed local target sends the PID and
uses identity compression. Explicit remote targets do not read the local token.
Rust sends the registered lease in `X-Vis-Client-Id`, as the contract requires.
Both use JSON accept except on SSE, where they ask for `text/event-stream`.

Rust does not retry general HTTP writes at the transport boundary. The shared
read wait is 30 seconds; some feature routes still use their own waits.
The Rust transport never prints raw transport exception text. Ordinary HTTP errors
prefer the server's top-level `message`, then `error.message`, then `gateway HTTP
<status>`. Auth submissions and form answers use fixed failure text in Rust. Error
presentation in the shell is normally “Gateway request failed”, a navigator error,
or a session notice; silent best-effort reads and writes are called out below.

## HTTP

| Operation | Clojure call site | Rust call site | Behavior and remaining differences |
|---|---|---|---|
| GET `/healthz` | `client.clj:333` | `client.rs:225` | Compatible newer releases do not trigger the reference 60-second update notice in Rust. Transport errors in Rust omit the diagnostic log path and group DNS and TLS with other network errors. |
| POST `/v1/clients` | `client.clj:368` | `client.rs:247` | Lease body matches; Rust also sends `X-Vis-Client-Id` on later calls, as required by the contract. |
| DELETE `/v1/clients/:cid` | `client.clj:294` | `client.rs:273` | Both ignore failure on shutdown. Rust waits at most two seconds in the network task. |
| GET `/v1/capabilities` | `client.clj:452` | `client.rs`, `network.rs`, `shell/attachments.rs` | C-x a a reads and holds successful capabilities, filters the Attach Files list and checks selection against the advertised limits (`screen.clj:3333–3338`, `:3394–3425`). Paste and drop input parity: keygap2 (a29). |
| GET `/v1/runtimes` | `client.clj:617` | `client.rs:318` | Treat a 404 as an empty catalog. Omit unavailable runtimes. |
| GET `/v1/events` | `client.clj:1978`, `client.clj:2393`, `client.clj:2530` | `events.rs:119` | See [Stream differences](#stream-differences). |
| GET `/v1/sessions` | `client.clj:729`, `client.clj:742` | `navigator.rs:202` | Rust revalidates the page using an ETag. Its window query has no `id_prefix`; startup prefix resolution only searches the returned first window. |
| POST `/v1/sessions` | `client.clj:627` | `client.rs` | Use the cold timeout. A repeated create with the same options reuses an unanswered key once (`client.clj:627–651`). Rust always asks to include resume. |
| GET `/v1/sessions/actions/search` | `client.clj:789` | `navigator.rs:219` | Rust sends `q`, `limit` and available scope filters. The startup read does not send `channel=tui` and filters its first 50 rows locally. |
| POST `/v1/sessions/actions/import` | `client.clj:2173` | `navigator.rs:368` | Root, group and retry key are query values; sends `application/octet-stream`. Rust accepts buffered bytes rather than streaming from a file. |
| GET `/v1/sessions/:sid` | `client.clj:688` | `session_state.rs:221` | Rust requests `include=resume` when opening a tab, and uses the returned cursor. |
| PATCH `/v1/sessions/:sid` | `client.clj:900`, `client.clj:905`, `client.clj:912`, `client.clj:917`, `client.clj:923` | `navigator.rs:327` | Rust sends edit objects from the navigator. The tools edit is not connected to a shell control. |
| DELETE `/v1/sessions/:sid` | `client.clj:834` | `navigator.rs:333` | Accepts empty success; navigator clears the local session row. |
| PUT `/v1/sessions/:sid/group` | `client.clj:1013` | `navigator.rs:330` | Sends nullable `group_id` as JSON. |
| PUT `/v1/sessions/:sid/read` | `client.clj:1019` | `session_state.rs:386` | Sends `{}`. Rust ignores the read receipt and any error in the background task. |
| POST `/v1/sessions/:sid/release` | `client.clj:1026` | `session_state.rs:396` | No request body. Rust ignores release failures on close. |
| GET `/v1/sessions/:sid/workspace` | `client.clj:1419` | `session_state.rs`, `network.rs`, `state/session.rs` | Use the resume workspace or get it before opening the tab. Read again at turn end with an unchanged-row guard (`screen.clj:11919`, `state.clj:2832–2844`, `:8256–8261`). |
| GET `/v1/sessions/:sid/usage` | `client.clj:441` | `navigator.rs:258` | Both request usage on demand. Rust hands the response and error to the navigator instead of the reference phase wrapper. |
| GET `/v1/sessions/:sid/forks` | `client.clj:1424` | `navigator.rs:257` | Rust keeps the wire turn rows. The fork UI assigns the displayed position. |
| POST `/v1/sessions/:sid/forks` | `client.clj:1439` | `navigator.rs:336` | Sends `through_turn_id` only for a partial fork; opens the returned session. |
| GET `/v1/sessions/:sid/slashes` | `client.clj:653` | `session_state.rs:379` | Rust sends `channel=tui`; on error the command list is left unchanged. |
| GET `/v1/sessions/:sid/keybindings` | `client.clj:668` | `session_state.rs`, `network.rs`, `shell/compose.rs` (keygap `ca30495ae`) | The keygap branch reads the session keymap, including on refresh, and treats a 404 as no bindings (`client.clj:668`). Not duplicated on this branch. |
| POST `/v1/sessions/:sid/keybindings/run` | `client.clj:677` | `session_state.rs`, `network.rs`, `shell/runtime.rs` (keygap `ca30495ae`) | The keygap branch sends the registered extension binding and shows its reply (`client.clj:677`). Not duplicated on this branch. |
| GET `/v1/projects` | `client.clj:838`, `client.clj:857` | `navigator.rs:193` | Rust requests `archived=include&include=groups` for the picker catalog. The normal read does not expose an owner filter. |
| POST `/v1/projects` | `client.clj:873` | `navigator.rs:273` | The Rust navigator sends `name` and `root`; it does not expose all project create fields. |
| GET `/v1/projects/overview` | `client.clj:864` | `navigator.rs:201` | Uses `dirty` and ETag revalidation. Rust keeps supplied dirty ID order; the reference sorts IDs before encoding. |
| POST `/v1/projects/actions/ensure` | `client.clj:875` | `navigator.rs:276` | The folder picker ensures a root-bound project with `root`; the transport supports an optional `name`. Automatic launch-directory ensure is not connected. |
| PATCH `/v1/projects/:pid` | `client.clj:887` | `navigator.rs:287` | Rust sends the edit map; the navigator displays a write failure. |
| DELETE `/v1/projects/:pid` | `client.clj:889` | `navigator.rs:290` | Sends `is_recursive=true` only when requested. An empty successful response is valid. |
| PATCH `/v1/projects/:pid/sessions` | `client.clj:928` | `navigator.rs`, `shell/surfaces.rs`, `network.rs` | Shift/Alt+Up or Down in Sessions reads the project and order, swaps one neighbor and writes the full order (`screen.clj:7884–7889`, `:12421–12452`). Tab-strip drag assessment: keygap2 (a29). |
| GET `/v1/session-groups` | `client.clj:936`, `client.clj:954` | `navigator.rs:240` | Revalidates the URL. Rust paginates by project ID and archived filter; workspace root and owner queries are not exposed. |
| POST `/v1/session-groups` | `client.clj:971` | `navigator.rs:295` | Uses `name`, project ID or root, and optional color. The Rust group form does not supply all optional group fields. |
| PATCH `/v1/session-groups/:gid` | `client.clj:988` | `navigator.rs:313` | Sends the group edit map; the navigator shows a write failure. |
| DELETE `/v1/session-groups/:gid` | `client.clj:1003` | `navigator.rs:316` | Sends `sessions=delete` only when deleting members as well. |
| GET `/v1/sessions/:sid/seq` | `client.clj:1958` | `client.rs:298` | Rust can read the sequence; the startup reader uses the resume cursor from the session detail instead. |
| GET `/v1/sessions/:sid/events-since` | `client.clj:1960` | `session_state.rs:263` | Sends `snapshot=true` and takes the first event for repair. |
| GET `/v1/sessions/:sid/turns` | `client.clj:1049`, `client.clj:1044` | `session_state.rs:256` | Uses `status=queued` for the queue mirror. Detached cancel uses an unfiltered read and selects a running or streaming turn by ID. It does not show a notification, as in the reference. |
| POST `/v1/sessions/:sid/turns` | `client.clj:1450` | `session_state.rs`, `state/session.rs` | Send one submit with a stable key. Preserve the gateway failure text instead of retrying a refused submit (`client.clj:1450–1453`, `:2703–2716`; `state.clj:8282–8294`). Rust keeps an unaccepted draft and shows a notice, not an error block. |
| GET `/v1/sessions/:sid/turns/:tid` | `client.clj:1038` | `session_state.rs:299` | Rust reads the stored turn for liveness/terminal repair. Owner long-poll and its 202/204 response variants are not used by either direct `get-turn` call. |
| PATCH `/v1/sessions/:sid/turns/:tid` | `client.clj:1455`, `client.clj:1462` | `session_state.rs:336` | Sends either `deliver` or one-based `queue_position`. |
| DELETE `/v1/sessions/:sid/turns/:tid` | `client.clj:1473` | `session_state.rs:328` | Deletes by turn ID; the reducer restores only the relevant draft or queue row. |
| POST `/v1/sessions/:sid/turns/:tid/cancel` | `client.clj:1494` | `session_state.rs`, `network.rs`, `state/session.rs` | Retry transport failures after 200 and 400 ms. A terminal refusal probes the turn; other failures keep the cancel pending for the 8-second self-heal (`state.clj:7222–7247`, `:7315–7338`, `:7375–7384`). No cancel toast. |
| POST `/v1/sessions/:sid/cancel-current` | `client.clj:1498` | `session_state.rs:102` | Fallback for a turn ID that is not known yet. Sends only the locally owned submit key; never sends an ownerless request. |
| POST `/v1/sessions/:sid/queue/send-now` | `client.clj:1467` | `session_state.rs:349` | No request body; gateway determines whether a row can be sent. |
| POST `/v1/sessions/:sid/drain-queue` | `client.clj:1511` | `session_state.rs:94` | Best-effort on open of an idle session with queued rows. The stream delivers the new turn; a failed write leaves the backlog queued. |
| GET `/v1/sessions/:sid/transcript` | `client.clj:1051`, `client.clj:1058` | `session_state.rs:240` | Rust requests attachment descriptors and paginates by offset and limit. The older/initial receipt sizes are set by the Rust reducer. |
| GET `/v1/sessions/:sid/turns/:tid/trace` | `client.clj:1074` | `session_state.rs:304` | Rust uses the full trace. The reference can send `before` and `trace_revision` for a bounded continuation. |
| GET `/v1/sessions/:sid/transcript.html` | `client.clj:2153` | `navigator.rs:20` | Reads bytes with a 120-second wait. The navigator export control is not connected to `navigator_export`. |
| GET `/v1/sessions/:sid/transcript.md` | `client.clj:2153` | `navigator.rs:21` | As HTML export, with a Markdown result. |
| GET `/v1/sessions/:sid/trajectory.json` | `client.clj:2153` | `navigator.rs:22` | As HTML export, with ATIF JSON bytes. |
| GET `/v1/sessions/:sid/snapshot` | `client.clj:2153` | `navigator.rs:23` | As HTML export, with snapshot bytes. |
| GET `/v1/sessions/:sid/activity/:aid` | `client.clj:494` | `session_state.rs:143` | Sends `after` and optional revision. Rust does not send page `limit` or search `q`. It does not distinguish conflict from unavailable at the transcript UI. |
| GET `/v1/sessions/:sid/activity/:aid/export` | `client.clj:519` | `session_state.rs:114` | The transcript exports the displayed retained record at its revision. On conflict, incomplete output or failure it gives a notice and does not change the clipboard. Joining separate retained and inline runs is not proved. |
| GET `/v1/sessions/:sid/artifacts` | `client.clj:460` | `client/media.rs:44`, `shell/runtime.rs`, `shell/surfaces.rs` | Fill the produced artifact rows of the attachments inspector (`artifact_inspector.clj:45–70`). Treat an omitted artifact array as empty. |
| POST `/v1/sessions/:sid/iterations/:iid/attachments` | `client.clj:472` | `session_state.rs:27` | Sends `filename`, `media_type` and UTF-8 `base64`; requires a positive integer `version`. The reference client method has no production caller. No gateway route or schema exists: person decides at cutover: land route or remove action. |
| GET `/v1/sessions/:sid/iterations/:iid/attachments/:idx` | `client.clj:1186`, `client.clj:1208` | `client/media.rs:24` | Rust streams into a bounded sink; it accepts 206 as well as 200. It does not send signed browser query values. |
| GET `/v1/sessions/:sid/turns/:tid/attachments` | `client.clj:1477` | `session_state.rs:357` | Sends `transcription_only=true`; neither the current refresh path nor Rust exposes the optional attachment `id` filter. |
| GET `/v1/sessions/:sid/turns/:tid/attachments/:aid` | `client.clj:1487` | `client/media.rs:33` | Rust accepts 206; reference direct byte read returns data on 200 only. See the iteration download row. |
| GET `/v1/sessions/:sid/tasks/:task-id` | `client.clj:2136` | `session_state.rs:108`, `network.rs`, `state/session.rs` | After a cancel refusal the task dock reads the task, reconciles only an unchanged row, and waits for SSE on acceptance (`state.clj:4229–4272`). |
| GET `/v1/sessions/:sid/tasks/:task-id/log` | `client.clj:2131` | `session_state.rs:173` | Reads the `lines` payload. Rust opens the full-screen task log. On failure it shows the read error in place of output. |
| POST `/v1/sessions/:sid/tasks/:task-id/cancel` | `client.clj:2126` | `session_state.rs:162` | No request body. A refusal or failed write triggers the task-state read; a successful receipt leaves settlement to SSE (`state.clj:4229–4272`). |
| GET `/v1/sessions/:sid/suggest` | `client.clj:2722` | `composer.rs`, `network.rs`, `shell/attachments.rs` | Attach Files reads up to 1,000 ranked workspace files (`file_picker.clj:13–21`, `attachment_intake.clj:154–158`). The inline composer suggestions are separate. |
| GET `/v1/fs` | `client.clj:2730` | `navigator.rs:255` | Sends `path`. The folder picker handles a missing listing as a read failure. |
| POST `/v1/fs/actions/mkdir` | `client.clj:2737` | `navigator.rs:343` | Sends `path` and `name`. |
| GET `/v1/sessions/:sid/views/input` | `client.clj:1520` | `session_state.rs:276` | Uses the `requests` array. Failed bootstrap reads do not abort the transcript load. |
| GET `/v1/sessions/:sid/views/live` | `client.clj:1528`, `client.clj:1537`, `client.clj:1547` | `session_state.rs:212` | Rust bootstrap reads live summaries. The apps picker lists attachment summaries with `placement=attachment&summary=true` and opens the selected app by ID. `keys-session-apps` compares the count, picker, and chat and side placements. This does not cover archived attachments. |
| GET `/v1/sessions/:sid/views/live/:view-id` | `client.clj:1556` | `apps.rs:20` | Wire API supports `since`; production repair still requests the whole view and does not apply the delta envelope here. |
| GET `/v1/sessions/:sid/views/live/:view-id/log` | `client.clj:1626` | `session_state.rs:201` | Both clients send `node`, `from`, `limit=200`, and `query`. The viewer shows “Could not read log. Enter to retry.” on failure. |
| POST `/v1/sessions/:sid/views/:view-id/actions` | `client.clj:1610`, `client.clj:1640` | `session_state.rs:184` | The view action sends the operator action map. Form submit and cancel refusals keep the form open, with field messages or a fixed error toast. Both clients treat a missing form (HTTP 404) as closed. |
| GET `/v1/apps` | `client.clj:1569` | `apps.rs:12`, `network.rs:395` | Reads global app summaries on fleet connect and after fleet elision, as in `screen.clj:3213`. Keeps held bodies; drops entries absent from the returned list. |
| GET `/v1/apps/:view-id` | `client.clj:1556` | `apps.rs:29`, `network.rs:625` | The global app overlay reads a summary or repairs a gap; tries a delta from the held seq, then reads the whole view if the delta does not fit (`app_surface.clj:2639`). Failed gap reads wait 2000 ms. |
| POST `/v1/apps/:view-id/actions` | `client.clj:1621` | `apps.rs:43`, `shell/global_apps.rs:69` | The Apps picker opens a global overlay with no session. Connect, controls, draft, and submit actions carry the same receipt and refusal data as `app_surface.clj:2697` and `:2899`. |
| POST `/v1/web/launches` | `client.clj:1154` | `apps.rs:68`, `shell/runtime.rs`, `network.rs` | Open a produced MCP app from the attachments inspector (`screen.clj:3585–3604`). Use its iteration and index. Open the one-use URL without showing its code. |
| GET `/v1/settings` | `client.clj:585` | `settings.rs:234` | Rust sends channel and context for inventory; the global default scope can be absent, rather than explicit. |
| POST `/v1/settings` | `client.clj:553`, `client.clj:560`, `client.clj:574`, `client.clj:580` | `settings.rs:247` | Sends `id`, scope, optional target, and action/value. Secret write failures show fixed text and cannot echo the submitted value. |
| GET `/v1/settings/:id` | `client.clj:567` | `settings.rs:242` | Rust reads by scope before writes with an expected value; an intervening change shows “Setting not saved”. |
| POST `/v1/settings/:id/preview` | `presets.clj:120` | `settings.rs:264` | Transport exists, but the settings preset editor does not issue the gateway preview. |
| POST `/v1/extensions/reload` | `client.clj:604` | `settings.rs:274` | Uses the cold timeout. Rust reloads the inventory and shows the extension reload report. |
| GET `/v1/sessions/:sid/model` | `client.clj:1088` | `settings.rs:281` | Rust reads the preference and default; does not use a process-wide session model cache. |
| PATCH `/v1/sessions/:sid/model` | `client.clj:1241` | `settings.rs:289` | Explicit pick or inheritance is sent to the gateway. The shell uses the generic write error dialog. |
| GET `/v1/router` | `client.clj:1897` | `settings.rs:307` | Supports `probe=changed` and context; Rust refresh and cache behavior depend on the caller. |
| PATCH `/v1/router` | `client.clj:1918`, `client.clj:1937`, `client.clj:1944` | `settings.rs:322` | Rust supports primary, fallback and provider thinking writes. The reference also applies additional provider defaults. |
| GET `/v1/provider-presets` | `client.clj:3316` | `settings.rs:341` | The JSON route exists. Provider setup UI coverage is not shown by this wire call. |
| POST `/v1/providers` | `client.clj:3332` | `settings.rs:346` | Rust accepts `base_url` and preset ID. The reference can also set optional label, endpoint and API fields. |
| DELETE `/v1/providers/:provider-id` | `client.clj:1312` | `settings.rs:359` | Sends no body. A gateway rejection is not retried. |
| GET `/v1/providers/:provider-id/status` | `client.clj:1692` | `settings.rs:374` | GET uses the context query when present. Rust returns canonical JSON rather than the reference status display projection. |
| GET `/v1/providers/:provider-id/limits` | `client.clj:1867` | `session_state.rs:415` | Reads the report with the current session context. The footer reads its canonical ranked cells or legacy quota rows. The active tab refreshes on provider change or after 60 seconds; a limits event also refreshes it. |
| GET `/v1/providers/:provider-id/models` | `client.clj:1879` | `settings.rs:376` | Rust sends explicit `show_all=false` when it does not request all models. Reference omits the false value. |
| POST `/v1/providers/:provider-id/reset-credits/consume` | `client.clj:1769` | `settings.rs:393` | Sends an account and retry key. Test of the full credit confirmation interaction is still open. |
| POST `/v1/providers/:provider-id/auth/start` | `client.clj:1268` | `settings.rs:461` | POST with no body and optional context session. OAuth flow tests do not prove a live browser interaction. |
| POST `/v1/providers/:provider-id/auth/complete` | `client.clj:1276`, `client.clj:1283` | `settings.rs:467` | Sends flow ID and either redirect URL or API key. Rust intentionally uses a fixed refusal to avoid showing submitted data. |
| POST `/v1/providers/:provider-id/auth/poll` | `client.clj:1292` | `settings.rs:465` | Sends `flow_id`. The OAuth controller owns polling, not the HTTP client. |
| POST `/v1/providers/:provider-id/auth/cancel` | `client.clj:1299` | `settings.rs:466` | Sends `flow_id` without retry. A protocol refusal ends cancellation. |
| POST `/v1/providers/:provider-id/logout` | `client.clj:1306` | `settings.rs:464` | No body; optional context session query. |
| GET `/v1/mcp/servers` | `client.clj:1327` | `settings.rs:408` | Scope and target are optional query values. A catalog read failure stays separate from an empty list. |
| POST `/v1/mcp/servers` | `client.clj:1336` | `settings.rs:421` | Sends name, spec and optional target; scope defaults to `global` in Rust. |
| DELETE `/v1/mcp/servers/:name` | `client.clj:1376` | `settings.rs:430` | Uses a percent-encoded name path and the optional scope query. |
| POST `/v1/mcp/servers/actions/test` | `client.clj:1349` | `settings.rs:423` | Uses the same spec body as save but does not save it. |
| POST `/v1/mcp/servers/:name/actions/enable` | `client.clj:1368` | `settings.rs:436` | Body carries `enabled`, scope and optional target. |
| POST `/v1/mcp/servers/:name/actions/kill` | `client.clj:1357` | `settings.rs:440` | No request body or scope in the current call. |
| POST `/v1/mcp/servers/:name/actions/start` | `client.clj:1363` | `settings.rs:443` | No request body or scope in the current call. |
| POST `/v1/mcp/servers/:name/auth/start` | `client.clj:1383` | `settings.rs:461` | Optional target body; Rust represents default scope explicitly. |
| POST `/v1/mcp/servers/:name/auth/complete` | `client.clj:1390` | `settings.rs:467` | Sends `input` rather than the provider-only `redirect_url`. Rejected inputs are not echoed. |
| POST `/v1/mcp/servers/:name/auth/poll` | `client.clj:1397` | `settings.rs:465` | Sends `flow_id` and no scope, as in the direct reference call. |
| POST `/v1/mcp/servers/:name/auth/cancel` | `client.clj:1402` | `settings.rs:466` | Sends `flow_id` and no scope, as in the direct reference call. |
| POST `/v1/mcp/servers/:name/auth/logout` | `client.clj:1406` | `settings.rs:482` | Uses `auth/logout` and the target body. |
| POST `/v1/voice/model` | `client.clj:2203` | `voice.rs:68` | Rust starts with a POST and reuses the query while the model loads. |
| GET `/v1/voice/model` | `client.clj:2203` | `voice.rs:90` | GET poll until ready or failed. Rust includes remediation text in a failed model message. |
| POST `/v1/speech/model` | `client.clj:2203` | `voice.rs:72` | Rust also supports an explicit license acknowledgement query, when supplied by the caller. |
| GET `/v1/speech/model` | `client.clj:2203` | `voice.rs:90` | Voice ID and engine remain fixed across model polls. |
| POST `/v1/sessions/:sid/voice` | `client.clj:2261` | `voice.rs:140` | Streams WAV, announces its length and cleans up the returned job. |
| GET `/v1/sessions/:sid/voice/jobs/:job-id` | `client.clj:2239` | `voice.rs:113` | Reads the job on an elided voice frame. |
| GET `/v1/sessions/:sid/voice/jobs/:job-id/events` | `client.clj:2239` | `voice.rs:94` | Shares the frame parser with session streams; speech job handling uses `is_done`, not turn cursor semantics. |
| DELETE `/v1/sessions/:sid/voice/jobs/:job-id` | `client.clj:2261` | `voice.rs:132` | Best-effort delete after completion or error. |
| POST `/v1/sessions/:sid/speech` | `client.clj:2292` | `voice.rs:168` | Supports both immediate audio and 202 job responses. Voice ID is sent in JSON `voice`. |
| GET `/v1/sessions/:sid/speech/jobs/:job-id` | `client.clj:2239` | `voice.rs:113` | Reads the job on an elided speech frame. |
| GET `/v1/sessions/:sid/speech/jobs/:job-id/events` | `client.clj:2239` | `voice.rs:94` | Same job protocol as voice; EOF before completion is a visible error. |
| GET `/v1/sessions/:sid/speech/jobs/:job-id/audio` | `client.clj:2292` | `voice.rs:200` | Reads audio after a completed job and streams it to a caller-owned file. |
| DELETE `/v1/sessions/:sid/speech/jobs/:job-id` | `client.clj:2292` | `voice.rs:132` | Best-effort delete; it must not hide an earlier error. |
| GET `/v1/automations` | `automations.clj:41` | `settings.rs:504` | Reads the list; its wire method does not establish a shell command for automations. |
| GET `/v1/automations/runs` | `automations.clj:43` | `settings.rs:512` | Queries `automation_id` and `limit=20`. |
| PATCH `/v1/automations/:automation-id` | `automations.clj:45` | `settings.rs:515` | Sends one Boolean `enabled` patch. |
| DELETE `/v1/automations/:automation-id` | `automations.clj:51` | `settings.rs:524` | No body and no retry; deletion errors go back to the caller. |
| POST `/v1/automations/:automation-id/run` | `automations.clj:47` | `settings.rs:518` | Sends `{}`; the response is one run. |
| POST `/v1/automations/:automation-id/secrets` | `automations.clj:49` | `settings.rs:521` | Sends `kind`. A secret result must not enter diagnostics; no secrets are used in replay tests. |

## Event types

| Type | Clojure call site | Rust call site | Behavior and remaining differences |
|---|---|---|---|
| `block.activity` | `chat.clj:1652` | `ingress.rs:281` | Expands compact receipts before setting form Activity; the receipt cache is local to the stream. |
| `block.output` | `chat.clj:1656` | `ingress.rs:285` | Finishes the named form and retains the output and display fields. |
| `block.preview` | `chat.clj:1641` | `ingress.rs:276` | Creates or updates a provisional form. |
| `block.started` | `chat.clj:1645` | `ingress.rs:277` | Marks the indexed form running. |
| `content.block.completed` | `chat.clj:1638` | `ingress.rs:265` | Clears the named delta accumulator. |
| `content.block.delta` | `chat.clj:1624` | `ingress.rs:246` | Uses UTF-16 offsets to merge delta fragments. |
| `content.block.started` | `chat.clj:1632` | `ingress.rs:268` | Projects recognized presentation block types. |
| `extensions.reloaded` | `chat.clj:1466` | `ingress.rs:171` | Refreshes slashes and model. Extension keybinding refresh is not wired to the shell. |
| `iteration.completed` | `chat.clj:1670` | `ingress.rs:289` | Settles the active iteration. |
| `iteration.error` | `chat.clj:1679` | `ingress.rs:290` | Sets the iteration error and available provider details. |
| `notification` | `chat.clj:1470` | `ingress.rs:182` | Passes the notification to session state. Fleet-scope notification presentation is not proved here. |
| `provider.limits_changed` | `chat.clj:1462` | `ingress.rs:170` | Refreshes the provider limit mirror with a revision guard. |
| `provider.retry` | `chat.clj:1686` | `ingress.rs:307` | Resets the pending provider output and adds routing status. |
| `queue.paused` | `chat.clj:1370` | `ingress.rs:157` | Sets the queue pause receipt so the composer can show its reason. |
| `queue.resumed` | `chat.clj:1378` | `ingress.rs:158` | Clears the pause receipt. |
| `session.agent_name_updated` | `chat.clj:1487` | `ingress.rs:175` | Changes the tab agent name. |
| `session.created` | `screen.clj:8259` | `ingress.rs:107` | Triggers a list refresh. Reference can refresh only the affected project and page. |
| `session.deleted` | `chat.clj:1490` | `ingress.rs:108` | Closes an open tab and refreshes the fleet window. |
| `session.goal_updated` | `chat.clj:1493` | `ingress.rs:176` | Updates the goal mirror. |
| `session.model_updated` | `chat.clj:1484` | `ingress.rs:172` | Updates the model preference and repaint state. |
| `session.status` | `screen.clj:8262` | `ingress.rs:105` | Triggers a cold list refresh; does not patch only the rows named in the frame. |
| `session.team_updated` | `chat.clj:1502` | `ingress.rs:177` | Merges team rows and clocks. |
| `session.title_updated` | `chat.clj:1456` | `ingress.rs:106` | Updates the open tab title and refreshes the list. |
| `settings.changed` | `screen.clj:8278` | `network.rs:398` | Rereads an open settings inventory. The reference also invalidates its settings cache when settings are closed. |
| `subscription.ready` | `chat.clj:1559` | `ingress.rs:130` | Seeds queue, task and team state and repairs a gap or inconsistent turn with bounded reads. |
| `event.elided` | `chat.clj:1555` | `ingress.rs:109` | Clears the Activity decode cache and asks for session repair. Fleet gaps refresh the session list and the global app list. |
| `task.started` | `chat.clj:1496` | `ingress.rs:178` | Adds the active task row. |
| `task.updated` | `chat.clj:1496` | `ingress.rs:178` | Updates the task row by sequence. |
| `task.ended` | `chat.clj:1496` | `ingress.rs:178` | Removes the active task row. |
| `turn.attachment_updated` | `chat.clj:1403` | `ingress.rs:159` | Refreshes words for the named turn when the change is `words`. |
| `turn.cancelled` | `chat.clj:1439` | `ingress.rs:133` | Settles the turn as cancelled. |
| `turn.completed` | `chat.clj:1413` | `ingress.rs:133` | Settles the turn and reconciles stored history when needed. |
| `turn.failed` | `chat.clj:1426` | `ingress.rs:133` | Settles the turn as failed with provider or error details. |
| `turn.input` | `chat.clj:1362` | `ingress.rs:306` | Adds the user input to the current iteration. |
| `turn.progress` | `chat.clj:1690` | `ingress.rs:325` | Projects progress phase and wait data. Unknown progress phases leave paint unchanged. |
| `turn.queued` | `chat.clj:1290` | `ingress.rs:143` | Upserts the queued row. |
| `turn.queued.updated` | `chat.clj:1310` | `ingress.rs:143` | Updates queued row delivery and content. |
| `turn.queued.moved` | `chat.clj:1325` | `ingress.rs:151` | Reorders rows from the received position list. |
| `turn.queued.deleted` | `chat.clj:1329` | `ingress.rs:144` | Drops the queued row; the reducer can restore a local draft. |
| `turn.queued.drained` | `chat.clj:1350` | `ingress.rs:144` | Drops the drained row. The blocking wait continues until the turn runs or settles. |
| `turn.queued.sent` | `chat.clj:1356` | `events/blocking.rs`, `ingress.rs:144` | Drops the sent row. For its own turn, the blocking stream resolves a sent receipt. |
| `turn.started` | `chat.clj:1385` | `ingress.rs:132` | Binds the active turn and removes its queue row. |
| `view.close` | `chat.clj:1534` | `ingress.rs:208`, `apps/fleet.rs:109` | Removes a closed fleet app from the footer count but keeps it readable, as in `state.clj:4712`. Session Ask and live pane close remain separate. |
| `view.open` | `chat.clj:1513` | `ingress.rs:183`, `apps/fleet.rs:109` | Opens session Ask or live pane. A fleet live view without a session mounts in the global store (`screen.clj:3235`, `state.clj:4699`). |
| `view.patch` | `chat.clj:1523` | `ingress.rs:195`, `apps/fleet.rs:109` | Applies contiguous fleet app patches or marks the stored app behind, as in `state.clj:4704`. Session live patching is separate. |
| `speech.job` | `client.clj:2241` | `voice.rs:94` | Handles `speech.job` on the separate job stream; an elided frame requests the stored job. |
| `voice.job` | `client.clj:2241` | `voice.rs:94` | Handles `voice.job` on the separate job stream with the same repair rule. |
| `gateway.connected` | `client.clj:2571` | `events.rs:139` | Fleet connection refreshes the session list and reads the global app list. The safety poll is separate. |
| `gateway.disconnected` | `client.clj:2448` | `events.rs:75` | Local lost signal marks the team stream down; resume uses the last delivered cursor. |

## Stream differences

`vis-tui-wire::events` owns `/v1/events`, cursors, Activity receipt expansion
and the frame decoder. The fleet connection has no replay cursor. The session
connection has one cursor per subscribed session. Both use a 60-second idle
limit and a 250 ms stepped reconnect delay up to 5 seconds. Rust advances the
cursor after enqueueing a decoded event, not after applying it in the foreground
reducer. An explicit rewind from ready or elision can move the cursor back and
sets a repair marker. Rust keeps the same connection when only the initial
cursor of an already attached session changes.

A direct submit and an attach to a running turn have a separate blocking
stream. It starts at zero and retries EOF, idle or failed HTTP five times with
250, 500, 750, 1000 and 1250 ms delays. Each retry uses the last delivered
cursor. The blocking reader checks the saved turn after an elision or a ready
frame that rewound or names a different current turn. When the retry budget
ends, the tab that still owns the turn starts a new wait at zero. The session
mirror continues to receive background events during the wait.

A direct submit that starts queued keeps its answer placeholder and opens the
same blocking reader at zero. It does not show a second row in the queue.
Open: the reader acknowledges delivery when its message enters the reducer
queue, not when the reducer applies it.

Fleet repair refreshes global apps and the open project and session windows.
The sidebar checks once a second and rereads when it is ready, and either a
minute passed since the last full poll or the set of sessions with drafts
changed. The Rust pager does not yet retain the reference's partial count and
move hints between full polls.

## Error presentation

A refused turn submit keeps the gateway text in the failed answer and restores
the draft only if the editor is still empty. Activity export refusal uses an
error toast. Log search keeps the current page with an inline retry message.
Task output failure opens the full task log with a read error. A refused form
stays open. The form shows field validation in place, or a fixed submit or cancel
failure toast. The toast does not include the answer or the HTTP error body.

Open: settings, media, navigator and startup errors still need a reference
review. The reference has a view-interrupt failure toast, but Esc closes the
explicit viewer before it reaches the handler that arms the stop. The live view
replay proves the close path, not an interrupt request or its error toast.

## Attach v2 boundary

Do not change the protocol here. The later port can replace the `/v1/events`
request builder and the reconnect/cursor policy in `vis-tui-wire::events` with
`GET /v1/attach` and `POST /v1/attach/:stream_id`. It also changes the cursor
seed now passed from `session_detail` to `network::open_session`, and bootstrap
and repair that depend on the ready envelope, including `state::ingress` and
`state::session`. The speech job routes continue to use the frame decoder but
are not session attach subscriptions. Update contract handshake projections and
re-record end-to-end worlds against protocol 24. Paint code must not know the
attach ID, route, or sequence semantics.

## What the tests establish

The wire crate uses canonical `gateway-answers.json`, `sdk-exchanges.json`,
`activity-stream.json` and loopback fixtures. Its tests check route, query, body,
selected headers, error and replay behavior. They do not prove that every
listed transport method has a UI caller or that every interaction has the same
notice. Keep the table open until those callers and end-to-end cases are in place.

### Fleet app replay

The fleet world uses the recorded session world and the app view from the SDK
exchange fixture. The script releases the three events that open, patch, and close a global app.
The scenario compares the footer count, app picker, changed button and final
footer. Run from `apps/vis-tui-rs` after you build `vis-tui` and `tuidiff`:

```sh
out=$(mktemp -d)
for theme in dark light; do
  ./e2e/turn.sh reference fleet-global-app "$theme" "$out/ref-$theme"
  ./e2e/turn.sh candidate fleet-global-app "$theme" "$out/rust-$theme"
  target/debug/tuidiff compare "$out/ref-$theme" "$out/rust-$theme"
done
```

### Turn reconnect replay

The reconnect world uses events and a saved reply from the recorded turn
stream. The tab opens during the turn. The mirror stays open at `:5` and does
not send a terminal event. The separate stream starts at `:0`, returns a
start and closes. Only the retry at `:1` returns the terminal event and lets
the client read the saved answer. Compare the settled transcript in dark and
light. The replay loop below includes this case.

### Direct submit queued before it starts

`turn-queued` uses the recorded turn stream. The POST first returns a queued
row. The mirror starts at cursor five and receives a queued event but no
start or completion. The blocking reader starts at zero; a script gate
holds the start until after the pending snapshot. The final snapshot checks
the saved answer and its Activity. Compare five snapshots per theme:

```sh
out=$(mktemp -d)
for theme in dark light; do
  e2e/turn.sh reference turn-queued "$theme" "$out/ref-$theme"
  e2e/turn.sh candidate turn-queued "$theme" "$out/rust-$theme"
  target/debug/tuidiff compare "$out/ref-$theme" "$out/rust-$theme"
done
```

### Error replays

`error-submit` refuses a direct submit before the gateway assigns a turn ID.
The script sets a fixed clock for the header and elapsed time. The transcript
shows the gateway text and the composer holds the submitted draft again.
`error-task-log` returns HTTP 503 after the user opens a background task.
The full-screen task log shows `Could not read the output: gateway HTTP 503`.
The log keeps the reference's tail controls and reads again once a second.
`error-activity-export` opens a retained Activity, refuses the whole-history
copy with HTTP 503, and checks the error toast without writing the clipboard.
`error-form` replays a form open, a submit HTTP failure, field validation on
the next submit, and a cancel HTTP failure. All three leave the form open.
`error-live-view` opens a background task's viewer, returns HTTP 503 for
Search, and captures the error, return to the viewer, and close.

From `apps/vis-tui-rs`, run both clients for all replay scenes:

```sh
CARGO_BUILD_JOBS=4 nice -n 10 cargo build -p tuidiff -p vis-tui
out=$(mktemp -d)
for scene in empty session interaction fleet-global-app reconnect error-submit \
             error-task-log error-activity-export error-form error-live-view; do
  mode=session
  world=$scene
  timing=1
  case $scene in
    empty) mode=empty; timing=0 ;;
    session) timing=0 ;;
    interaction) world=session; timing=0 ;;
    error-activity-export) timing=0 ;;
    error-form|error-live-view) mode=live-motion ;;
  esac
  export TUIDIFF_WORLD="e2e/worlds/$world.json"
  export TUIDIFF_SCENARIO="e2e/scenarios/$scene.tuid"
  export TUIDIFF_TIMING=$timing
  for theme in dark light; do
    if [[ $scene == fleet-global-app ]]; then
      bash e2e/turn.sh reference "$scene" "$theme" "$out/ref-$scene-$theme"
      bash e2e/turn.sh candidate "$scene" "$theme" "$out/rust-$scene-$theme"
    else
      bash e2e/reference.sh "$mode" "$theme" "$out/ref-$scene-$theme"
      bash e2e/candidate.sh "$mode" "$theme" "$out/rust-$scene-$theme"
    fi
    target/debug/tuidiff compare "$out/ref-$scene-$theme" "$out/rust-$scene-$theme"
  done
done
```
