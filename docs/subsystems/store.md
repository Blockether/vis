# SQLite Store coverage

SQLite uses `session_root` for session roots. Routing logs live at `logs/<date>/routing/<session>.jsonl` (`vis_store::logs`). Verify HTTP behavior at the route.

## Join points

- At startup the gateway picks a backend behind `vis_store::Store`, which combines domain traits such as `SessionStore`, `TurnStore` and `CouncilStore`. The native store thread maps typed commands to these traits. It hands a read that needs none of its memory (`NativeStore::read`) to a reader thread with its own connection. The hand-over is in queue order, so the read sees each earlier write, and it uses one snapshot. A small read (`NativeStore::read_now`, `NativeStore::session`) runs on the thread that asks while the store thread has no job, and else takes the queue. A store in memory has no readers. Slow work of a write runs before its job enters the queue: `PackedStep`, `PackedForms` and `ReplayStep` carry JSON that is already packed, and tool output and routing logs are written beside the thread. An open step stays plain text, because the next change replaces it. Keep SQL and synchronous reads outside `vis-gateway-core`. The caller supplies process identity for pending turns, Tasks and Activity.
- The Activity presenter validates events and builds durable rows for `activity_apply`. It groups rows and bounds wire pages by rows, bytes and search. Iteration and trace assembly load the Activity history reference. Storage skips guesses from operation names and legacy inline views.
- The host resolves external attachment URIs. SQLite saves goals and compares revisions in one write. Callers handle transitions and events.
- The host scheduler and delivery worker alone use private automation fields. They run work, send callbacks and manage credentials. Serialize public fields for clients. For agent follow-up, the host checks authorization, leader activation and process ownership. The store enforces durable status.
- Devices and APNs credentials use `devices.json`. Pairing, Web Push keys and MCP JSON, tokens and secrets use separate host files. The gateway owns routing and leases. Extension API records use generic aggregates.
- The store thread does not scale images. `store/pictures.rs` keeps up to 64 MB of images that are ready to send, so each one is read, scaled and encoded once.

## Session context

The gateway builds `ctx` in memory. `NativeStore::set_session_public` and
`Worker::set_omitted_images` update only the gateway cache. A restart clears
these fields. `FinishTurn` carries no context snapshot.

`TurnStore` reads fold intents, pressure measurements and attachment
reinspections from the session's latest branch. Each save checks the turn
and state IDs. A stale run gets `Ok(false)` and changes nothing.

When migrating a backend, keep these facts with their source turn states.
Discard the old `session_turn_state.ctx` projection after extracting the facts.
Leave turn history and logs intact.

### Fold events

SQLite stores changes in `session_fold_event`. Replay the active chain across
all retries in `depth DESC, fact_position ASC, version ASC, id ASC` order.
Each event has two JSON arrays. Drop the entries at the strictly increasing,
zero-based indices in `removed`, measured against the array before the event.
Then append the intents in `added`.

Migration compares successive snapshots, including inherited ones. It skips
identical snapshots and drops `session_turn_state.fold_intents` after recording
the changes. A fork copies events from all retries to the destination state
in version and event ID order. Deleting a state cascades to its events.

The gateway reuses a session's `FoldSnapshot` while `fold_head` matches.
The cache uses the context TTL, LRU eviction and size cap. Changes to the
global session revision alone leave the snapshot valid.

### Transcript steps

`session_turn_step` has one row per attempt and step position. `view` is the step
as the gateway sends it ([Transcript](../TRANSCRIPT.md)). `step_put` replaces a row
only with a higher revision. `iteration_id` names the saved model call of the step.
The host reads the files of the step through it.

`turn_finish` closes an open step of its run. `interrupt_open_steps` closes the steps
that a stopped gateway left open.

Migration adds the empty table and rewrites no row, so its time does not grow with
the store. A turn from before generation 50 has only `session_turn_iteration` rows.
The host reads them as steps with revision 1 and the status of the row.

## Add a backend

1. Create a backend crate under `crates/gateway/` and implement `vis_store::Store`. Use `vis_store::Error`, including `Error::Conflict` for a lost write race and `Error::Closed` for a closed store.
2. Add `vis-store` as a dev-dependency with `conformance`. Run each `vis_store::conformance::CASES` entry on a fresh store, as in `vis-store-sqlite/tests/conformance.rs`.
3. Add a name to `NAMES` and a variant to `Backend` in `crates/gateway/vis-gateway-server/src/store/backend.rs`. `db_spec.backend` selects it at startup. The worker holds `Box<dyn vis_store::Store>`.
4. Add a row to `docs/deps/vis-gateway-server.md` and check both release binary sizes.

## Operation map

| Operation | Store method or remaining work |
|---|---|
| store version | `store_version` |
| state root | `state_root` |
| change session root | `session_change_root` |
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
| fork session at turn | `session_fork_with_state` |
| agent info | `agent_info` |
| agent list | `agent_list` |
| agents of sessions | `agents_of` |
| one session page | `session_page` |
| pages of a session list | `session_pages` |
| agent checkpoint | `agent_checkpoint` |
| agent update | `agent_update` |
| agent claim iteration | `agent_claim_iteration` |
| list session states | `session_states` |
| latest session state id | `session_latest_state_id` |
| session roots | `session_roots` |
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
| get Space | `space_get` |
| list Spaces | `space_list` |
| create Space | `space_create` |
| update Space | `space_update` |
| delete Space | `space_delete` |
| add session to Space | `space_add_session` |
| remove session from Space | `space_remove_session` |
| Space session ids | `space_session_ids` |
| project session ids | `project_session_ids` |
| session read marks | `session_read_marks` |
| seed session read marks | `session_seed_read_marks` |
| mark session read | `session_mark_read` |
| store session turn | `turn_create` |
| update session turn | `turn_finish` |
| store iteration | `iteration_append` |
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
| read attachment bytes | `attachment_bytes` — Returns inline bytes. External `storage_uri` resolution is a host seam. |
| append iteration attachment | `append_iteration_attachment` |
| search | `search` |
| turn history | `turn_history` |
| read fold head | `fold_head(sid)` returns the fold revision and the newest event ID on the active chain (0 if empty). |
| append a fold | `append_fold(turn, state, prior_revision, removed, intent)` checks active ownership and revision, records removals and one new intent, increments the revision and marks pressure stale in one write. It skips reading or packing the full array. A failed check returns `Ok(false)`. |
| read folds | `session_folds(sid)` returns `FoldFacts`. The initial `revision` is 0 and `intents` is an empty JSON array. |
| save folds | `save_folds(turn, state, prior_revision, intents)` replaces the array through the same event store with the same revision and pressure rules. |
| read pressure | `session_pressure(sid)` returns `PressureFacts` with an optional `measurement` and a `stale` flag. |
| save pressure | `save_pressure(turn, state, measurement)` records the measurement and clears `stale`. |
| read attachment reinspections | `session_reinspections(sid)` maps attachment IDs to iteration numbers. |
| record an attachment reinspection | `save_reinspection(turn, state, attachment, iteration)` |
| create extension aggregate | `extension_aggregate_create` |
| put extension aggregate | `extension_aggregate_put` |
| get extension aggregate | `extension_aggregate_get` |
| list extension aggregates | `extension_aggregate_list` |
| delete extension aggregates | `extension_aggregate_delete` |
| swap extension aggregate | `extension_aggregate_swap` |
| council source | `council_source` |
| council get | `council_get` |
| council replay | `council_replay` |
| council insert | `council_insert` — Pings belong to recipient sessions, not turns; compare replay fingerprints at the caller. |
| council page | `council_page` |
| council pending | `council_pending` — Every `pending` ping of the recipient in the Space. State, not a cursor, stops a second delivery. |
| council unanswered | `council_unanswered` |
| council delivered | `council_delivered` — Records `delivered_turn_id` and `delivered_at`. |
| council interrupt | `council_interrupt` — Reply-required pings the turn saw, and its own task entry. |
| council unavailable | `council_unavailable` |
| activity apply | `activity_apply` — Reducer and event validation are host seams. The store owns identity, visibility, transitions, counts, and revision. |
| activity settle | `activity_settle` |
| activity page | `activity_records` returns full, visible rows in keyset order under one read snapshot. The native gateway applies page bounds, projection, grouping, and search. Bash handle presentation still needs the presenter. |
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
| agent resume | `agent_resume` |
| agent team counts | `agent_team_counts` |
| agent end orphan | `agent_end_orphan` |
| team clocks | `team_clocks` |
| latest session notes | `latest_session_notes` |
| turn published after | `turn_published_after` |
| council settle | `council_settle` |
| export session tree | Not implemented. Export must read the tree in one snapshot, resolve offloaded bytes through the attachment host, and deduplicate them by SHA-256. A raw SQL dump is not a portable snapshot. |
| import session tree | Not implemented. Import must remap the full graph, resolve the destination root and group under the same writer, retain the import receipt, and settle live rows. Committing only a subset would corrupt the restored tree. |
| with read snapshot | Not public. Multi-step reads in this crate already use one SQLite read transaction. The core port needs a typed compound read before callers can request arbitrary cross-operation snapshots; do not expose a connection or call public readers under the writer lock. |
| store transcript step | `step_put` |
| read transcript steps | `turns_steps` — Has only steps that the gateway sent. |
| close steps of a stopped gateway | `interrupt_open_steps` |
| session turn window | `session_turn_window` |
| previous session request usage | `previous_session_request_usage` |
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
