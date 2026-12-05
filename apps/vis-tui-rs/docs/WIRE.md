# Gateway wire used by the reference TUI

This describes the reference checkout, not the incoming attach-v2 protocol. Put HTTP and SSE in `vis-tui-wire`. In `vis-tui`, put wire ingestion behind one adapter that emits typed reducer actions. Paint code must not parse wire events. After attach-v2 lands, replace the adapter and replay tests, not the state and paint APIs.

## Routes

Path names and schema references come from `packages/vis-contract/resources/vis-contract/schema/gateway.json` (`x-vis-routes`). `#name` below means `gateway.json#/$defs/name`; a qualified link names a different schema file. The query column lists the declared query keys. The body and values column narrows those keys or adds body details where needed. A response lists the transport and declared schema, plus status-specific responses when they have a different transport or schema. The caller is in `client.clj` unless prefixed with its namespace. `—` means the contract declares no value in that column.

### Connection

| Method and path | Query | Body and values | Response | Caller |
|---|---|---|---|---|
| GET `/healthz` | — | — | json `#health` | `health-probe` |
| POST `/v1/clients` | — | json `#client_lease_request`; kind=tui-client; pid for launcher-managed loopback only | json `#client_lease` | `ensure-client!` |
| DELETE `/v1/clients/:cid` | — | — | json `#client_release` | `release-client!` |
| GET `/v1/capabilities` | — | — | json `#capabilities` | `capabilities` |
| GET `/v1/runtimes` | — | — | json `#runtime_list` | `available-runtimes` |
| GET `/v1/events` | `sids`, `scope`, `app_patches`, `app_opens`, `topic`, `session` | sids=sid:cursor (comma list) or scope=fleet; app_patches=elided, app_opens=summary | sse | `sse-response!`, `open-mux-events!`, `fleet-subscribe!` |

### Sessions and projects

| Method and path | Query | Body and values | Response | Caller |
|---|---|---|---|---|
| GET `/v1/sessions` | `limit`, `after`, `root`, `project_id`, `id_prefix`, `group_id`, `dirty`, `ids`, `grouped`, `group_limit`, `group_offset`, `shelf_limit`, `include_empty`, `archived` | limit, after, root, project_id, id_prefix, ids, dirty, grouped, archived, group_limit, group_offset, shelf_limit | json `#session_list`; 304 empty | `list-sessions`, `list-sessions-page` |
| POST `/v1/sessions` | `include` | json `#session_create_request`; include=resume; normalized launch options, id and idempotency key | json `#session_created` | `create-session!` |
| GET `/v1/sessions/actions/search` | `q`, `root`, `project_id`, `group_ids`, `dirty`, `after`, `limit`, `channel`, `archived` | — | json `#session_search` | `search-sessions` |
| POST `/v1/sessions/actions/import` | `root`, `group_id`, `key` | binary; root, group_id, key; binary snapshot or ATIF | json `#session` | `import-session!` |
| GET `/v1/sessions/:sid` | `include` | include | json `#session` | `soul` |
| PATCH `/v1/sessions/:sid` | — | json `#session_edit`; one of project_id, is_favorite, title, tools, archived | json `#session` | `assign-project!`, `set-session-favorite!`, `set-session-title!`, `set-session-tools!`, `set-session-archived!` |
| DELETE `/v1/sessions/:sid` | — | — | empty | `close-session!` |
| PUT `/v1/sessions/:sid/group` | — | json `#session_group_assign`; group_id (nullable) | json `#session` | `assign-session-group!` |
| PUT `/v1/sessions/:sid/read` | — | json `#session_mark_read`; empty JSON object | json `#session_read` | `mark-session-read!` |
| POST `/v1/sessions/:sid/release` | — | — | empty | `release-session-runtime!` |
| GET `/v1/sessions/:sid/workspace` | — | — | json `#session_workspace` | `session-workspace-info` |
| GET `/v1/sessions/:sid/usage` | — | — | json `#session_usage` | `session-usage` |
| GET `/v1/sessions/:sid/forks` | — | — | json `#session_fork_turns` | `fork-points` |
| POST `/v1/sessions/:sid/forks` | — | json `#session_fork` | json `#session_wrapped` | `fork-session!` |
| GET `/v1/sessions/:sid/slashes` | `channel` | channel | json `#session_slashes` | `session-slashes` |
| GET `/v1/sessions/:sid/keybindings` | — | — | json `#keybinding_list` | `session-keybindings` |
| POST `/v1/sessions/:sid/keybindings/run` | — | json `#keybinding_run`; key, optional group | json `#keybinding_run_result` | `run-session-keybinding` |
| GET `/v1/projects` | `owner`, `include`, `archived` | filters; archived=include and include=groups for search catalog | json `#project_list` | `list-projects`, `project-search-catalog` |
| POST `/v1/projects` | — | json `#project_create` | json `#project` | `create-project!` |
| GET `/v1/projects/overview` | `dirty` | dirty session IDs | json `#project_overview`; 304 empty | `projects-overview` |
| POST `/v1/projects/actions/ensure` | — | json `#project_ensure` | json `#project` | `ensure-project-for-root!` |
| PATCH `/v1/projects/:pid` | — | json `#project_edit` | json `#project` | `update-project!` |
| DELETE `/v1/projects/:pid` | `is_recursive` | session disposition | empty; 200 json `#project_delete_result` | `delete-project!` |
| PATCH `/v1/projects/:pid/sessions` | — | json `#project_order`; order (session IDs) | json `#project_sessions_moved` | `reorder-project-sessions!` |
| GET `/v1/session-groups` | `project`, `root`, `owner`, `archived`, `limit`, `offset` | — | json `#session_group_page`; 304 empty | `list-session-groups`, `list-session-groups-page` |
| POST `/v1/session-groups` | — | json `#session_group_create` | json `#session_group` | `create-session-group!` |
| PATCH `/v1/session-groups/:gid` | — | json `#session_group_edit` | json `#session_group` | `update-session-group!` |
| DELETE `/v1/session-groups/:gid` | `sessions` | sessions=delete for cascade; otherwise leave members | json `#session_group_deleted` | `delete-session-group!` |

### Turns, transcript, files and tasks

| Method and path | Query | Body and values | Response | Caller |
|---|---|---|---|---|
| GET `/v1/sessions/:sid/seq` | — | — | json `#session_seq` | `current-seq` |
| GET `/v1/sessions/:sid/events-since` | `snapshot`, `tasks`, `cursor`, `replay` | snapshot=true (use first event) | json `#session_events` | `session-events-snapshot` |
| GET `/v1/sessions/:sid/turns` | `status` | status=queued for queue mirror | json `#turn_list` | `list-turns`, `queued-turns` |
| POST `/v1/sessions/:sid/turns` | — | json `#turn_request`; input, attachments, delivery and idempotency in turn request | json `#turn` | `submit-turn!` |
| GET `/v1/sessions/:sid/turns/:tid` | `owner_wait_ms` | — | json `#turn`; 202 `#client_calls`; 204 `#owner_turn_wait_timeout` | `get-turn` |
| PATCH `/v1/sessions/:sid/turns/:tid` | — | json `#turn_queue_edit`; deliver or queue_position | json `#turn` | `mark-queued-turn!`, `move-queued-turn!` |
| DELETE `/v1/sessions/:sid/turns/:tid` | — | — | json `#turn_cancel` | `delete-queued-turn!` |
| POST `/v1/sessions/:sid/turns/:tid/cancel` | — | — | json `#turn_cancel`; 200 `#turn_cancel_refusal`; 202 `#turn_cancel_success` | `cancel-turn!` |
| POST `/v1/sessions/:sid/cancel-current` | — | json `#turn_cancel_current`; idempotency_key of submitted turn | json `#turn_cancel`; 200 `#turn_cancel_refusal`; 202 `#turn_cancel_success` | `cancel-current-turn!` |
| POST `/v1/sessions/:sid/queue/send-now` | — | — | json `#queue_send_now` | `send-queue-now!` |
| POST `/v1/sessions/:sid/drain-queue` | — | — | json `#turn_queue_step` | `drain-idle!` |
| GET `/v1/sessions/:sid/transcript` | `attachments`, `limit`, `offset`, `iteration_limit` | offset, limit | json `#transcript` | `transcript`, `transcript-page` |
| GET `/v1/sessions/:sid/turns/:tid/trace` | `before`, `trace_revision` | — | json `#turn_trace` | `turn-trace` |
| GET `/v1/sessions/:sid/transcript.html` | — | — | html | `session-export` |
| GET `/v1/sessions/:sid/transcript.md` | — | — | markdown | `session-export` |
| GET `/v1/sessions/:sid/trajectory.json` | — | — | json `#session_atif` | `session-export` |
| GET `/v1/sessions/:sid/snapshot` | — | — | binary | `session-export` |
| GET `/v1/sessions/:sid/activity/:aid` | `after`, `limit`, `q`, `revision` | after, limit, q, revision; 409 means the record changed | json `#activity_page` | `activity-page` |
| GET `/v1/sessions/:sid/activity/:aid/export` | `revision` | revision; reject the incomplete-export marker | binary; 200 text/plain | `activity-export` |
| GET `/v1/sessions/:sid/artifacts` | — | — | json `#session_artifacts` | `session-artifacts` |
| POST `/v1/sessions/:sid/iterations/:iid/attachments` | — | JSON (no declared schema); filename, media_type, base64; require positive version | JSON revision receipt expected; no route or schema in this checkout | `save-artifact-text!` |
| GET `/v1/sessions/:sid/iterations/:iid/attachments/:idx` | `download`, `expires` | — | binary; 200 */*; 206 */* | `iteration-attachment-bytes`, `iteration-attachment-to-file!` |
| GET `/v1/sessions/:sid/turns/:tid/attachments` | `id`, `transcription_only` | transcription_only=true for words and metadata | json `#turn_attachments` | `turn-attachments` |
| GET `/v1/sessions/:sid/turns/:tid/attachments/:aid` | `download`, `expires` | — | binary; 200 */*; 206 */* | `turn-attachment-bytes` |
| GET `/v1/sessions/:sid/tasks/:task-id` | `include_record` | — | json `#task_status` | `get-task` |
| GET `/v1/sessions/:sid/tasks/:task-id/log` | — | — | json `#task_log` | `task-log` |
| POST `/v1/sessions/:sid/tasks/:task-id/cancel` | — | — | json `#task_cancel` | `cancel-task!` |
| GET `/v1/sessions/:sid/suggest` | `kind`, `q`, `limit` | kind=file, q, limit=20 by default | json `#session_suggestions` | `suggest-files` |
| GET `/v1/fs` | `path` | path | json `#fs_listing` | `browse-directories` |
| POST `/v1/fs/actions/mkdir` | — | json `#mkdir_request`; path, name | json `#fs_entry` | `create-directory!` |

### Views and web launch

| Method and path | Query | Body and values | Response | Caller |
|---|---|---|---|---|
| GET `/v1/sessions/:sid/views/input` | — | — | json `#view_requests` | `input-views` |
| GET `/v1/sessions/:sid/views/live` | `placement`, `archived`, `summary` | summary=true, placement=attachment, archived=true as applicable | json `#app_list` | `live-views`, `app-views`, `app-summaries` |
| GET `/v1/sessions/:sid/views/live/:view-id` | `since` | since; delta if available and shorter, otherwise full app | json `#app_view` | `app-read` |
| GET `/v1/sessions/:sid/views/live/:view-id/log` | `node`, `from`, `limit`, `query` | node, from, limit, query | json `#view_log` | `live-view-log` |
| POST `/v1/sessions/:sid/views/:view-id/actions` | — | json `view.json#/$defs/operator_action`; input/live action or app draft, submit or change | json `#view_outcome` | `app-action!`, `view-action!` |
| GET `/v1/apps` | `archived`, `summary` | summary=true | json `#app_list` | `global-apps` |
| GET `/v1/apps/:view-id` | `since` | since | json `#app_view` | `app-read` |
| POST `/v1/apps/:view-id/actions` | — | json `view.json#/$defs/operator_action` | json `#view_outcome` | `global-app-action!` |
| POST `/v1/web/launches` | — | request a browser launch receipt | json `#web_launch` | `mcp-app-url` |

### Settings, models, providers and MCP

| Method and path | Query | Body and values | Response | Caller |
|---|---|---|---|---|
| GET `/v1/settings` | `scope`, `target_id`, `channel`, `context_session_id` | channel, scope, target_id, context_session_id | json `#settings` | `settings` |
| POST `/v1/settings` | `scope`, `target_id`, `channel`, `id`, `action`, `value` | json `#setting_write`; id, scope, target_id, action, optional value | json `#setting` | `change-setting!`, `toggle-setting!`, `set-setting-value!`, `inherit-setting!` |
| GET `/v1/settings/:id` | `scope`, `target_id`, `channel`, `context_session_id` | scope, target_id | json `#setting` | `setting` |
| POST `/v1/settings/:id/preview` | — | json `#setting_preview`; slot, value and optional target | json `#setting_preview_result` | `presets/preview!` |
| POST `/v1/extensions/reload` | — | json `#settings_target` | json `#extension_reload` | `reload-extensions!` |
| GET `/v1/sessions/:sid/model` | — | — | json `#session_model` | `session-model-answer` |
| PATCH `/v1/sessions/:sid/model` | — | json `#session_model_write` | json `#session_model` | `set-session-model!` |
| GET `/v1/router` | `probe`, `context_session_id` | context_session_id; probe=changed when refreshing | json `#router_fleet` | `router` |
| PATCH `/v1/router` | — | json `#router_edit`; primary, fallback and scoped provider defaults | json `#router_patch` | `patch-router!`, `set-router-default!`, `set-router-fallback!` |
| GET `/v1/provider-presets` | — | — | json `#provider_presets` | `provider-presets` |
| POST `/v1/providers` | — | json `#provider_add` | json `#router_fleet` | `gateway-add-provider!` |
| DELETE `/v1/providers/:provider-id` | — | — | json `#router_fleet` | `provider-remove!` |
| GET `/v1/providers/:provider-id/status` | `context_session_id` | context_session_id | json `#provider_status` | `provider-status` |
| GET `/v1/providers/:provider-id/limits` | `context_session_id` | context_session_id | json `#provider_limits` | `provider-limits` |
| GET `/v1/providers/:provider-id/models` | `show_all`, `context_session_id` | show_all, context_session_id | json `#provider_models` | `provider-models` |
| POST `/v1/providers/:provider-id/reset-credits/consume` | — | json `#provider_reset` | json `#provider_reset_outcome` | `consume-provider-reset-credit!` |
| POST `/v1/providers/:provider-id/auth/start` | `context_session_id` | context_session_id | json `#provider_auth` | `provider-auth-start!` |
| POST `/v1/providers/:provider-id/auth/complete` | `flow_id`, `redirect_url` | json `#provider_flow_complete`; flow_id with callback data, or api_key | json `#provider_auth` | `provider-auth-complete!`, `provider-auth-submit-key!` |
| POST `/v1/providers/:provider-id/auth/poll` | `flow_id` | json `#provider_flow`; flow_id | json `#provider_auth` | `provider-auth-poll!` |
| POST `/v1/providers/:provider-id/auth/cancel` | `flow_id` | json `#provider_flow`; flow_id | json `#provider_auth` | `provider-auth-cancel!` |
| POST `/v1/providers/:provider-id/logout` | `context_session_id` | context_session_id | json `#provider_auth` | `provider-logout!` |
| GET `/v1/mcp/servers` | `scope`, `target_id` | scope, target_id | json `#mcp_servers` | `mcp-servers` |
| POST `/v1/mcp/servers` | `scope`, `target_id` | json `#mcp_server_write`; name, server, scope, target_id | json `#mcp_server` | `mcp-save-server!` |
| DELETE `/v1/mcp/servers/:name` | `scope`, `target_id` | scope, target_id | json `#mcp_deleted` | `mcp-delete-server!` |
| POST `/v1/mcp/servers/actions/test` | `scope`, `target_id` | json `#mcp_server_write`; name, server, scope, target_id | json `#mcp_test` | `mcp-test-server!` |
| POST `/v1/mcp/servers/:name/actions/enable` | `scope`, `target_id` | json `#mcp_server_enabled` | json `#mcp_server` | `mcp-set-server-enabled!` |
| POST `/v1/mcp/servers/:name/actions/kill` | `scope` | — | json `#mcp_server` | `mcp-kill-server!` |
| POST `/v1/mcp/servers/:name/actions/start` | `scope` | — | json `#mcp_server` | `mcp-start-server!` |
| POST `/v1/mcp/servers/:name/auth/start` | — | json `#mcp_auth_start` | json `#mcp_auth_flow` | `mcp-auth-start!` |
| POST `/v1/mcp/servers/:name/auth/complete` | `scope` | json `#mcp_auth_complete` | json `#mcp_auth_flow` | `mcp-auth-complete!` |
| POST `/v1/mcp/servers/:name/auth/poll` | `scope` | json `#mcp_auth_flow_request`; flow_id | json `#mcp_auth_flow` | `mcp-auth-poll!` |
| POST `/v1/mcp/servers/:name/auth/cancel` | `scope` | json `#mcp_auth_flow_request`; flow_id | json `#mcp_auth_cancelled` | `mcp-auth-cancel!` |
| POST `/v1/mcp/servers/:name/auth/logout` | `scope`, `target_id` | json `#mcp_scope` | json `#mcp_token_status` | `mcp-auth-logout!` |

### Voice and speech

| Method and path | Query | Body and values | Response | Caller |
|---|---|---|---|---|
| POST `/v1/voice/model` | `engine` | engine, voice_id if set | json `#voice_model` | `prepare-speech-model!` |
| GET `/v1/voice/model` | `engine` | engine, voice_id if set | json `#voice_model` | `prepare-speech-model!` |
| POST `/v1/speech/model` | `engine`, `is_license_accepted`, `voice_id` | engine, voice_id if set | json `#voice_model` | `prepare-speech-model!` |
| GET `/v1/speech/model` | `engine`, `voice_id` | engine, voice_id if set | json `#voice_model` | `prepare-speech-model!` |
| POST `/v1/sessions/:sid/voice` | `engine` | binary; engine; WAV request stream | json `#voice_job` | `transcribe-audio!` |
| GET `/v1/sessions/:sid/voice/jobs/:job-id` | — | read when event is elided | json `#voice_job` | `await-speech-job!` |
| GET `/v1/sessions/:sid/voice/jobs/:job-id/events` | — | — | sse `#job_event_payload` | `await-speech-job!` |
| DELETE `/v1/sessions/:sid/voice/jobs/:job-id` | — | — | json `#forgotten` | `transcribe-audio!` |
| POST `/v1/sessions/:sid/speech` | `engine` | json `#speech_request`; engine; text and optional voice | json `#voice_job`; 200 audio/* | `synthesize-speech!` |
| GET `/v1/sessions/:sid/speech/jobs/:job-id` | — | read when event is elided | json `#voice_job` | `await-speech-job!` |
| GET `/v1/sessions/:sid/speech/jobs/:job-id/events` | — | — | sse `#job_event_payload` | `await-speech-job!` |
| GET `/v1/sessions/:sid/speech/jobs/:job-id/audio` | — | — | binary; 200 audio/* | `synthesize-speech!` |
| DELETE `/v1/sessions/:sid/speech/jobs/:job-id` | — | — | json `#forgotten` | `synthesize-speech!` |

### Automations

| Method and path | Query | Body and values | Response | Caller |
|---|---|---|---|---|
| GET `/v1/automations` | — | — | json `#automations_list` | `automations/fetch` |
| GET `/v1/automations/runs` | `automation_id`, `status`, `session_id`, `limit` | automation_id, limit=20 | json `#automations_run_list` | `automations/runs` |
| PATCH `/v1/automations/:automation-id` | — | json `#automations_patch`; enabled | json `#automations_automation` | `automations/set-enabled!` |
| DELETE `/v1/automations/:automation-id` | — | — | json `#automations_deleted` | `automations/delete!` |
| POST `/v1/automations/:automation-id/run` | — | empty JSON object | json `#automations_run` | `automations/run-now!` |
| POST `/v1/automations/:automation-id/secrets` | — | json `#automations_secret_request`; kind | json `#automations_secret_created` | `automations/secret!` |

## SSE ingestion

The server event envelope and payloads are in `gateway.json` (`session_event`, `session_event_type`, `job_event_type`, `job_event_payload`, `job_elided_payload`). The event parser keys on the JSON `type`, not the SSE `event:` line. Handler abbreviations:

- **C:** `chat/gateway-event->chunk` → `chat/deliver-gateway-event!` → turn callback in `state` → `state/make-progress-render-updater`, `progress/update-entry`. These chunks update the live transcript, not the fleet list.
- **L:** `chat/gateway-lifecycle-event->chunk` → `screen/subscribe-session-live!` → the named `state` action or side-effect function. `turn.input` also feeds turn progress, where `progress/update-entry` holds the in-iteration input. Turn IDs with position or creation time also emit `:turn-metadata`, even when the visible chunk is nil.
- **F:** `screen/apply-fleet-frame!` and its `apply-global-app-frame!` / `app-surfaces/fleet-app-frame` helpers.
- **R:** `client/deliver-session-event!`, `client/read-sse-stream!` / `client/sse-event-action`, and live stream subscriptions. This is the transport/wait path, not a second reducer.
- **J:** `client/await-speech-job!` (same frame reader, separate route and state).

| Event | Handler | State or effect |
|---|---|---|
| `block.activity` | C | `:form-activity`; replace the form's structured Activity as decoded against that stream's form history |
| `block.output` | C | `:form-result`; finish one form, including output, display fields and duration |
| `block.preview` | C | `:tool-preview`; fill in source and provisional form slot |
| `block.started` | C | `:form-start`; mark a form running and update the code shown |
| `content.block.completed` | C | Remove the delta accumulator for this block; final content comes from the turn/iteration path |
| `content.block.delta` | C | Merge by block offset and update reasoning, assistant prose or tagged content |
| `content.block.started` | C | Create a presentation block when the gateway includes one |
| `extensions.reloaded` | L | Refresh session model and reload slash commands and extension keybindings |
| `iteration.completed` | C | `:iteration-final`; settle current iteration and update usage/results |
| `iteration.error` | C | `:iteration-error`; surface failure for the iteration |
| `notification` | L | Push a global or tab-scoped notice with id, source, level, title and TTL |
| `provider.limits_changed` | L | Invalidate provider limit snapshot and request refresh |
| `provider.retry` | C | `provider-retry-event->chunk`; reset in-flight provider output and publish routing fallback status |
| `queue.paused` | L | `:sync-queue-paused`; show who paused the queue and why |
| `queue.resumed` | L | `:sync-queue-paused`; clear the pause flag |
| `session.agent_name_updated` | L | `:sync-agent-name`; update the tab name and dock labels |
| `session.created` | F | Refresh project counts and the expanded page that owns the new session |
| `session.deleted` | L, F | Close the tab; remove the session from project/sidebar and picker lists |
| `session.goal_updated` | L | `:sync-session-goal`; replace the goal displayed in the footer |
| `session.model_updated` | L | `:sync-session-model`; update cached model preference and repaint the chip |
| `session.status` | F | Patch sidebar/picker live, awaiting and current-turn fields; read ordering/counts again as needed |
| `session.team_updated` | L | `agent-team/team-updated!`; merge changed agent rows and clocks |
| `session.title_updated` | L, F | Set tab title and update sidebar/picker rows |
| `settings.changed` | F | `dialogs/note-settings-changed!`; invalidate settings view inventory |
| `subscription.ready` | L, R | Seed queue and turn mirrors, tasks and team; reread model, Ask and app summaries; repair a rewind or mismatched turn |
| `event.elided` | L, F, R | Clear Activity decode state; repair the affected session; refetch fleet apps and lists or check terminal turn row |
| `task.started` | L | `:sync-background-tasks`; add an active task |
| `task.updated` | L | `:sync-background-tasks`; replace task row by sequence |
| `task.ended` | L | `:sync-background-tasks`; remove task from active list |
| `turn.attachment_updated` | L | For `change=words`, refresh attachment transcript on the matching queued/staged/settled item |
| `turn.cancelled` | L, R | `:sync-turn-terminal`; settle as canceled and stop waiting |
| `turn.completed` | L, R | `:sync-turn-terminal`; settle with answer, usage and status; stop waiting |
| `turn.failed` | L, R | `:sync-turn-terminal`; settle with provider/error details; stop waiting |
| `turn.input` | L, C | `:user-input`; append the input delivered into the current iteration |
| `turn.progress` | C | Update progress phase, spinner, provider wait, tool label or readiness (see below) |
| `turn.queued` | L, R | `:sync-queued-turn`; insert or update queue row |
| `turn.queued.updated` | L, R | `:sync-queued-turn`; update delivery and content |
| `turn.queued.moved` | L, R | `:sync-queued-turn`; reorder by position |
| `turn.queued.deleted` | L, R | Drop the row and settle its waiter as deleted |
| `turn.queued.drained` | L, R | Drop drained row and settle its waiter when the reason maps to a settled status |
| `turn.queued.sent` | L, R | Drop row and settle waiter as sent with target turn and iteration |
| `turn.started` | L | `:sync-turn-clock`, `:sibling-turn-started`; stamp start, bind active turn and remove it from queue |
| `view.close` | L, F | Close Ask by request id; record/drop live pane or close global app |
| `view.open` | L, F | Open Ask form or live pane by id; add app summary or full app |
| `view.patch` | L, F | Apply patch by sequence; mark app behind for elided patches and repair on demand |
| `speech.job` | J | Update job progress; read elided job by id; end on `is_done` or surface `error` |
| `voice.job` | J | Same rule; return transcribed text on success |
| `gateway.connected` | F, R | Local synthetic marker: start or refresh fleet lists; multiplexed sinks see connection restored |
| `gateway.disconnected` | R, L | Local synthetic marker: show lost stream on the team; retry without clearing the cursor |

`turn.progress` maps `extension-readiness` and `starting` to extension wait state; `attachment-transcription` to progress and recording counts; `provider-call`, `provider-wait` and `running-block` (including the old language-specific alias) to spinner state, monotonic deadlines and model/CPU labels; `response-parse`, `bash-run`, `bash-bg` and `tool` to phase labels. Unknown progress labels do not change paint. `context.updated`, `speech.committed`, `speech.invalidated`, `voice.admission`, `voice.input_overflow`, `voice.playback`, `voice.speech`, and `voice.utterance` have no TUI state handler in this checkout. Do not equate the live voice stream with the TUI's WAV job stream.

## Target, discovery and lease

- `main/parse-args` → `client/configure!`: flag values win over `VIS_GATEWAY_URL` and `VIS_GATEWAY_TOKEN`. With no selected URL, use `http://127.0.0.1:7890` and read `VIS_HOME/gateway.token` if no other token was supplied. Do not read the local token for an explicitly selected address. `target-entry` accepts HTTP/HTTPS, optional path prefix and bare host; explicit schemes without a port get their standard port. Do not print tokens, raw transport exception messages or full OAuth callback data.
- The thin executable does not start a daemon. `vis-agent tui` does this in `com.blockether.vis.internal.gateway.client/ensure-gateway!` and `gateway.discovery/discover-or-start!`: locate the per-database registry in `~/.vis/gateway/registry/<sha256(db)>.json`, check process lifetime and handshake, coordinate with the spawn lock, and wait for the registry after managed detached start. A selected remote target is attached without starting or stopping anything there. `run-tui!` holds the launcher lease and passes URL/token in the child environment. It sets `VIS_TUI_LOCAL_GATEWAY` only for the local child. Keep managed-daemon responsibilities in the launcher rather than a second discovery implementation in the terminal.
- `health-probe` checks `/healthz`; `check-target!` requires a successful status and compatible contract protocol ranges. A compatible newer gateway raises a notice, not a restart. `gw-send!` adds protocol/version headers and sends the configured secret as bearer and `X-Vis-Gateway-Secret`; use PID header and identity compression for the launcher-managed local target, gzip otherwise. Registered TUI clients POST `kind=tui-client` and local PID when applicable. On exit close readers and release the lease. Closing a tab may release only its runtime, not the full client lease or saved session.
- Session and project window reads can revalidate by URL with `If-None-Match`. On 304, use the prior JSON body. When the 64-entry cache limit is reached, clear it before retaining the new body. Clear target state on configuration change.

## Replay, reconnect and repair

- `read-sse-frames!` reads UTF-8 data lines, accepts either spacing after `data:`, joins data lines until the blank separator and ignores comments and other fields. It decodes compact Activity frames with a cache local to that stream. Clear it on `event.elided`. Frame size is a contract bound. The idle watchdog closes a stream after 60 seconds with no line; the server heartbeat is about 15 seconds.
- `mux-subscribe!` shares one connection and cursor per session across local listeners, and one process-wide connection across those sessions. A set change bumps an epoch, closes the old stream and starts a new one. Do not restart just because another listener joins an existing session. Demultiplex by `session_id`. Commit a cursor only after sinks finish; on sink failure stop that read so it can replay. Advance seq monotonically except when a ready or replay-unavailable envelope names an explicit earlier cursor; set `is_repair` for that rewind. Close the stream when the set becomes empty. On a drop emit the local lost marker and reconnect in 250 ms increments up to 5 seconds while subscribers remain.
- The fleet stream has no replay or cursor. On reconnect regenerate the cold lists and apply deltas to loaded windows. Coalesce affected pages and project counts. `screen/start-projects-refresh!` has a 60-second safety poll. Only shown app data is streamed: opens are summaries and patches can be elided. Read the body or a bounded delta when the surface needs it.
- The blocking turn stream uses the same route with one session, forwards its own progress and shared queue events, and waits only for that turn. On ready with the wrong current turn or on a relevant elision, ask for the stored turn to catch a terminal result. Retry dropped/non-200 streams from the last delivered cursor, up to 5 retries at 250 ms increments. On exhaustion surface a disconnect error, not an empty reply. A speech job stream reads the job when a frame is elided and deletes the job on completion or failure.
- `screen/repair-session!`, `state/reconcile-in-flight-state` and `state/repair-session-mirrors` use ready snapshots, transcript pages, turn/list/trace reads and current view reads to replace mirrors after a gap. `state/turn-liveness-probe-due?` checks a quiet active turn; normal SSE updates avoid that poll. Preserve generation and sequence guards so a slow answer cannot overwrite a newer tab or patch.

## Known reference gap

`client/save-artifact-text!` sends the artifact revision POST listed above. This checkout has no matching handler or `x-vis-routes` operation. Do not substitute the session upload or agent-note route; they have different effects. Verify the gateway side of this operation before enabling editing in Rust.
