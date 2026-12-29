# Store

The gateway keeps its durable state behind the `vis_store::Store` trait. SQLite is the only backend.
Session roots are in the table `session_root`. Routing logs live at `logs/<date>/routing/<session>.jsonl` (`vis_store::logs`). Verify HTTP behavior at the route.

## Join points

- At startup the gateway picks a backend behind `vis_store::Store`, which combines domain traits such as `SessionStore`, `TurnStore` and `CouncilStore`. The native store thread maps typed commands to these traits. It hands a read that needs none of its memory (`NativeStore::read`) to a reader thread with its own connection. The hand-over is in queue order, so the read sees each earlier write, and it uses one snapshot. A small read (`NativeStore::read_now`, `NativeStore::session`) runs on the thread that asks while the store thread has no job, and else takes the queue. A store in memory has no readers. Slow work of a write runs before its job enters the queue: `PackedStep`, `PackedForms` and `ReplayStep` carry JSON that is already packed, and tool output and routing logs are written beside the thread. An open step stays plain text, because the next change replaces it. Keep SQL and synchronous reads outside `vis-gateway-core`. The caller supplies the process identity for turns and pending turns.
- The store has no Activity tables. The Activity of a block is part of the step in `session_turn_step.view`.
- The host resolves external attachment URIs. SQLite saves goals and compares revisions in one write. Callers handle transitions and events.
- The host scheduler and delivery worker alone use private automation fields. They run work, send callbacks and manage credentials. Serialize public fields for clients. For agent follow-up, the host checks authorization, leader activation and process ownership. The store enforces durable status.
- Devices are in `devices.json`, APNs credentials in `apns.json` and the push relay in `relay.json`. Pairing, Web Push keys, MCP tokens and MCP secrets have their own host files. The gateway owns routing and leases. Extension API records use generic aggregates.
- The store thread does not scale images. `store/pictures.rs` keeps up to 64 MB of images that are ready to send, so each one is read, scaled and encoded once.

## Session context

The gateway builds `ctx` in memory. `NativeStore::set_session_public` and
`Worker::set_omitted_images` update only the gateway cache. A restart clears
these fields. `FinishTurn` carries no context snapshot.

`TurnStore` reads fold intents, pressure measurements and attachment
reinspections from the session's latest branch. Each save checks the turn
and state IDs. A stale run changes nothing: it gets `Ok(false)`, or `Ok(None)` from `append_fold`.

### Fold events

SQLite stores changes in `session_fold_event`. Replay the active chain across
all retries in `depth DESC, fact_position ASC, version ASC, id ASC` order.
Each event has two JSON arrays. Drop the entries at the strictly increasing,
zero-based indices in `removed`, measured against the array before the event.
Then append the intents in `added`.

A fork copies events from all retries to the destination state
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

A slash command calls no model. It saves its one step beside its `session_turn_iteration` row.

### Schema changes

`vis_schema.generation` names the shape of the store. A gateway opens only a store of its
own generation. It refuses any other store with an error and changes nothing. There are no
migrations: a change of the schema, or of the JSON in a column, raises `GENERATION`.

## Add a backend

1. Create a backend crate under `crates/gateway/` and implement `vis_store::Store`. Use `vis_store::Error`, including `Error::Conflict` for a lost write race and `Error::Closed` for a closed store.
2. Add `vis-store` as a dev-dependency with `conformance`. Run each `vis_store::conformance::CASES` entry on a fresh store, as in `vis-store-sqlite/tests/conformance.rs`.
3. Add a name to `NAMES` and a variant to `Backend` in `crates/gateway/vis-gateway-server/src/store/backend.rs`. `db_spec.backend` selects it at startup. The worker holds `Box<dyn vis_store::Store>`.
4. Add a row to `docs/deps/vis-gateway-server.md` and check both release binary sizes.

## The port

`crates/gateway/vis-store/src/port.rs` declares each operation. Its comment there says what the operation promises.
`Store` joins these traits:

| Trait | Holds |
|---|---|
| `SessionStore` | Sessions, their states, roots and goals, forks, snapshots, runtime checkpoints and the saved prompt cache request |
| `NavigationStore` | Projects, Spaces and read marks |
| `TurnStore` | Turns, their runs, folds, pressure and attachment reinspections |
| `IterationStore` | Model calls with their counters, code and tool forms |
| `StepStore` | Transcript steps |
| `AttachmentStore` | Attachments, their transcripts and the edits of HTML pages |
| `UsageStore` | Token, cost and request statistics |
| `AgentStore` | Subagents, their state and the clocks of a team |
| `CouncilStore` | Council entries, pings and replies |
| `AutomationStore` | Automations, their runs and callback requests |
| `SecretStore` | Secrets that the gateway masks |
| `AggregateStore` | State of extensions and small records of the gateway, by owner, kind and key |
| `SettingStore` | Settings of a session |
| `QueueStore` | Queued and parked turns, and the runs that a stopped gateway left |

Rules that a caller needs:

- A write that sees a busy store can run again. The closure of `edit_session_settings` and the hook of
  `session_fork_with_state` must have no effect outside the store.
- Several reads that must agree run in one `Reader::snapshot`.
- `append_fold` checks the active run and the fold head. A failed check returns `None` and changes nothing.
- `attachment_bytes` returns bytes that are in the store. The host reads an attachment that has a `storage_uri`.
- `project_reorder_sessions` with `adopt` also moves sessions of other projects into this one.
- A Council ping belongs to a recipient session, not to a turn. Its state stops a second delivery, not a cursor.
- `snapshot_tree` reads one session. It leaves out Council. `restore_snapshot` gives the rows new IDs and takes no settings.

`vis-store-sqlite` has more methods than the port. Only its own code and its tests use them.
