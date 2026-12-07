# SQLite Store coverage

The SQL schema generation is 29. The store keeps no logs: generation 29 moved
the model routing trace to `logs/<date>/routing/<session>.jsonl`
(`vis_store_sqlite::logs`). This list maps the 184 store operations to
native entry points or gives the reason for a gap. A listed method is not
proof of HTTP behavior.

## Join points

- The native gateway owns the store thread. Map its typed commands to
  `SqliteStore`. Keep SQL and synchronous reads out of `vis-core`. Use
  caller-supplied process identity for pending turns, Tasks, and Activity.
- The Activity presenter checks lifecycle events and produces durable rows for
  `activity_apply`. It groups rows and enforces row, byte, and search bounds
  for the wire page. Iteration and trace assembly must hydrate the returned
  Activity history reference. The storage reader does not infer a view from an
  operation name or use a legacy inline view as an ersatz durable page.
- `claim_attachment_compaction` clears the marker before it gives the host the
  bytes. The media worker calls `finish_attachment_compaction` with the
  original bytes for the compare-and-set. Resolve external attachment URIs in
  the host; a path reference is not an inline payload.
- Goals and goal revisions are in SQLite. The caller implements goal status
  transitions and event emission; the store compares revisions in one write.
- Automation SQLite operations do not start scheduled work, send callbacks, or
  manage credentials. Only the host scheduler and delivery worker use the
  private columns. Do not serialize these rows directly into client replies.
- For agent follow-up, the host enforces authorization, leader activation, and
  owner process checks. The store enforces budget and durable status changes.
- SQLite has no native devices, pairing, push, MCP, or API gateway tables.
  Devices and APNs credentials use `devices.json`; pairing, Web Push keys
  and MCP JSON, token, and secret files are separate host files.
  API routing and client leases belong to the gateway, while extension API
  records use the generic aggregate store. This store adds no replacement
  tables or host adapters for these paths.

## Operation map

| Operation | Store method or remaining work |
|---|---|
| store version | `store_version` |
| workspace insert | `workspace_insert` |
| workspace update state | `workspace_update_state` |
| workspace update label | `workspace_update_label` |
| workspace touch focus | `workspace_touch_focus` |
| repo focus get | `repo_focus_get` |
| repo focus set | `repo_focus_set` |
| workspace get | `workspace_get` |
| workspace list by repo | `workspace_list_by_repo` |
| workspace for session | `workspace_for_session` |
| session state list for workspace | `session_states_for_workspace` |
| session state set workspace | `session_state_set_workspace` |
| store session | `session_create` |
| get session | `session_get` |
| resolve session id | `session_resolve_id` |
| list sessions | `session_list` |
| search session ids | `session_search_ids` |
| search session matches | `session_search` |
| find session by external | `session_find_by_external` |
| update session title | `session_update_title` |
| get session goal | `session_goal` |
| compare session goal | `session_compare_goal` |
| claim session | `session_claim` |
| delete session tree | `session_delete_tree` |
| fork session | `session_fork` |
| fork session at turn | `session_fork_at_turn` |
| agent info | `agent_info` |
| agent list | `agent_list` |
| session page facts | `session_page_facts` |
| agent checkpoint | `agent_checkpoint` |
| agent update | `agent_update` |
| agent claim iteration | `agent_claim_iteration` |
| routing locked? | `session_routing_locked` |
| lock routing | `session_lock_routing` |
| list session states | `session_states` |
| latest session state id | `session_latest_state_id` |
| session workspace roots | `session_workspace_roots` |
| get session prompt cache state | `session_prompt_cache` |
| set session prompt cache state | `session_set_prompt_cache` |
| get session model pref | `session_model_pref` |
| set session model pref | `session_set_model_pref` |
| scoped settings | `scoped_settings` |
| set scoped setting | `set_scoped_setting` |
| edit scoped settings | `edit_scoped_settings` |
| get project | `project_get` |
| list projects | `project_list` |
| get project by root | `project_get_by_root` |
| create project | `project_create` |
| update project | `project_update` |
| delete project | `project_delete` |
| set session project | `session_set_project` |
| set session favorite | `session_set_favorite` |
| set session archived | `session_set_archived` |
| reorder project sessions | `project_reorder_sessions` — Pass `adopt = false`. |
| adopt and reorder project sessions | `project_reorder_sessions` — Pass `adopt = true`. |
| get session group | `group_get` |
| list session groups | `group_list` |
| archived session group ids | `archived_group_ids` |
| create session group | `group_create` |
| update session group | `group_update` |
| delete session group | `group_delete` |
| set session group | `session_set_group` |
| session group session ids | `group_session_ids` |
| project session ids | `project_session_ids` |
| session read marks | `session_read_marks` |
| seed session read marks | `session_seed_read_marks` |
| mark session read | `session_mark_read` |
| store session turn | `turn_create` |
| update session turn | `turn_finish` |
| store iteration | `iteration_append` |
| list session turns by status | `turns_by_status` |
| list session turns | `session_turns` |
| list session turns meta | `session_turns_meta` |
| read session turn | `session_turn` |
| read session turns | `session_read_turns` |
| session turn stats | `all_session_turn_stats` — Pass `listed_only = false`. |
| listed session turn stats | `all_session_turn_stats` — Pass `listed_only = true`. |
| session usage stats | `session_usage` |
| session subagent usage | `session_subagent_usage` |
| session extension usage | `session_extension_usage` |
| retry session turn | `turn_retry` |
| list session turn states | `turn_states` |
| list turn attachments | `turn_attachments` |
| set turn attachment transcription | `turn_attachment_set_transcription` |
| list turns attachments | `turns_attachments` |
| list turn all attachments | `turn_all_attachments` |
| list session attachments | `session_attachments` |
| list session attachments meta | `session_attachments_meta` |
| list session turn iterations | `turn_iterations` — Does not load or project the first page of a durable Activity history. |
| list session turns iterations | `turns_iterations` — Does not load or project the first page of a durable Activity history. |
| list session turns iterations meta | `iterations_meta` — Byte-free latest-attempt projection; do not use `turns_iteration_usage` for this read. |
| list iterations | `iterations_exact` — Does not load or project the first page of a durable Activity history. |
| latest turn request usage | `turn_latest_request_usage` |
| list iteration attachments | `iteration_attachments` |
| list iterations attachments | `iterations_attachments` |
| list iteration attachments meta | `iteration_attachments_meta` |
| list iterations attachments meta | `iterations_attachments_meta` |
| read attachment | `attachment_get` — Returns row descriptors and inline bytes; external bytes are a host seam. |
| read attachment bytes | `attachment_bytes` — Returns inline bytes. External `storage_uri` resolution is a host seam. |
| append iteration attachment | `append_iteration_attachment` |
| search | `search` |
| turn history | `turn_history` |
| checkpoint session turn ctx | `turn_checkpoint_ctx` |
| load latest ctx | `session_latest_ctx` |
| load ctx history | `session_ctx_history` |
| create extension aggregate | `extension_aggregate_create` |
| put extension aggregate | `extension_aggregate_put` |
| get extension aggregate | `extension_aggregate_get` |
| list extension aggregates | `extension_aggregate_list` |
| delete extension aggregates | `extension_aggregate_delete` |
| swap extension aggregate | `extension_aggregate_swap` |
| council source | `council_source` |
| council get | `council_get` |
| council replay | `council_replay` |
| council insert | `council_insert` — Resolve inferred recipient activation in a side-effect-free callback; compare replay fingerprints at the caller. |
| council bind wake | `council_bind_wake` |
| council hold | `council_hold` |
| council held | `council_held` |
| council page | `council_page` |
| council pending | `council_pending` |
| council unanswered | `council_unanswered` |
| council delivered | `council_delivered` |
| council interrupt | `council_interrupt` |
| council unavailable | `council_unavailable` |
| activity apply | `activity_apply` — Reducer and event validation are host seams. The store owns identity, visibility, transitions, counts, and revision. |
| activity settle | `activity_settle` |
| activity page | `activity_records` returns full, visible rows in keyset order under one read snapshot. The native gateway applies page bounds, projection, grouping, and search. Bash handle presentation still needs the presenter. |
| council wakes | `council_wakes` |
| council wake pending? | `council_wake_pending` |
| council skip wake | `council_skip_wake` |
| automation list | `automation_list` |
| automation stamps | `automation_stamps` |
| automation last runs | `automation_last_runs` |
| automation get | `automation_get` |
| automation put | `automation_put` |
| automation delete | `automation_delete` |
| automation upsert owned | `automation_upsert_owned` |
| automation delete owned | `automation_delete_owned` |
| automation delete other owners | `automation_delete_other_owners` |
| automation claim run | `automation_claim_run` |
| automation run | `automation_run` |
| automation runs | `automation_runs` |
| automation update run | `automation_update_run` |
| automation prune runs | `automation_prune_runs` |
| automation enqueue delivery | `automation_enqueue_delivery` |
| automation due deliveries | `automation_due_deliveries` |
| automation update delivery | `automation_update_delivery` |
| store queued turn attachments | `store_queued_turn_attachments` |
| list queued turn attachments | `queued_turn_attachments` |
| replace session queue | `replace_session_queue` |
| store parked turn | `store_parked_turn` |
| delete pending turn | `delete_pending_turn` |
| list pending turns | `list_pending_turns` |
| list session parked turns | `list_session_parked_turns` — Caller supplies an owner check. This operation does not inspect process state. |
| agent extend budget | `agent_extend_budget` |
| agent resume | `agent_resume` |
| agent team counts | `agent_team_counts` |
| agent end orphan | `agent_end_orphan` |
| team clocks | `team_clocks` |
| latest turn prose | `latest_turn_prose` |
| latest session notes | `latest_session_notes` |
| turn published after | `turn_published_after` |
| council settle | `council_settle` |
| export session tree | Not implemented. Export must read the tree in one snapshot, resolve offloaded bytes through the attachment host, and deduplicate them by SHA-256. A raw SQL dump is not a portable snapshot. |
| import session tree | Not implemented. Import must remap the full graph, resolve destination workspace and group under the same writer, retain the import receipt, and settle live rows. Committing only a subset would corrupt the restored tree. |
| claim next attachment compaction | `claim_attachment_compaction` |
| finish attachment compaction | `finish_attachment_compaction` |
| set turn attachment transcription status | `turn_attachment_set_transcription_status` |
| set attachment audio | `set_attachment_audio` |
| with read snapshot | Not public. Multi-step reads in this crate already use one SQLite read transaction. The core port needs a typed compound read before callers can request arbitrary cross-operation snapshots; do not expose a connection or call public readers under the writer lock. |
| read turn trace | `turn_trace` — Durable Activity references still need the first-page join. |
| session turn window | `session_turn_window` |
| previous session request usage | `previous_session_request_usage` |
| session fold count | `session_fold_count` |
| list session turns council inputs | `turns_council_inputs` |
| council get many | `council_get_many` |
| agent info many | `agent_info_many` |
| council obligation states | `council_obligation_states` |
| latest child turn | `latest_child_turn` |
| task reserve | `task_reserve` — Row builder may be called again after a busy write. |
| task stage end | `task_stage_end` |
| task published | `task_published` |
| task intents | `task_intents` |
| activity running owners | `activity_running_owners` |
