# Session context: implementation plan

Status: proposed. This is a cutover plan, not the current SDK. Start from the
contract at `1259ddab6`. See [Prompt parts](PROMPT.md) for message placement.

The gateway owns one session state. A runtime reads a snapshot. An extension
reads only the fields allowed for that call. The model sees a small view.
A fold changes what the model can see, not what happened in the session.

**Release invariant:** applying the next update to the state recoverable from
this exact request must yield the current prompt view. No change costs no
message. A retry, fold or cache miss must not bring back a removed field.

## 1. Cut over the contract

Put the shared types, field ownership, optional fields, limits and fixtures in
`contract/`. Reference the same definitions from `runtime-session.json` and
`runtime-protocol.json`. Close each projection to unknown keys. Do not copy the
schema into each SDK. Keep one public spelling, no fallback reads or dual writes.

| Current path | Target and rule |
| --- | --- |
| `session.id`, `session.runtime_id` | `session.id`, `session.runtime` |
| `session.root` path | `session.root` references `filesystem` by ID; omit if unavailable |
| `session.turn`, `session.scope` | `scope.{turn,iter,form}` once; `form` is the one-based form about to run |
| `session.agent` | `agent`; omit redundant session ID and self leader ID; keep parent and leader for children |
| `session.env.host` | `environment`; clock is runtime-only |
| `session.env.project`, `session.vc` | `project.{kind,language,vc}` |
| `filesystem.roots`, `session.access.builtin_roots` | `filesystem[id]` with path, optional description and source |
| `session.access` | `access`; `is_jailed` becomes `jailed`; keep deny, network and reload rules |
| `session.access.filesystem` | `access.filesystem[id]` is `read-only` or `read-write` |
| `session.utilization` | `budget.{input,limit,compress_at}` in tokens |
| `session.shells`, `session.apps` | `shells[id]`, `apps[id]`; key by ID, not array position |
| `session.council` | `council.{group,pending}`; the queue owns acknowledgements |
| `session.goal_status`, `session.goal_objective` | `goal.{status,objective}`; no goal means no key |
| Free extension keys, `session.env.extensions` | `extensions[extension_id]` for declared facts; derive counts from the registry |

Inventory `symbols`, `omitted_images`, child budgets, app notes and every other
reader before changing the wire. Assign each a typed owner or document its
removal. Keep message-specific notices with the message. Reject duplicate IDs,
dangling grants, empty paths, unknown modes and repeated name/mode in a root.
Use stable host IDs, not list indices or runtime-specific variable names. An
entry alone never grants access. Do not turn built-in paths into new grants.

Example runtime snapshot, with no goal or council:

```json
{
  "session":{"id":"s1","runtime":"example","root":"project"},
  "scope":{"turn":4,"iter":15,"form":1},
  "agent":{"role":"leader","interactive":true},
  "environment":{"os":"macos","shell":"bash","clock":"2026-12-15T12:42:58Z"},
  "project":{"kind":"monorepo","language":"rust","vc":"git"},
  "filesystem":{"project":{"path":"/work/vis"},"lib":{"path":"/work/lib"}},
  "access":{"jailed":false,"changes_require":"reload","filesystem":{"project":"read-write","lib":"read-only"}},
  "budget":{"input":55510,"limit":204000,"compress_at":183600},
  "shells":{"t307":{"command":"cargo test -j2","status":"running","uptime_ms":60000,"idle_ms":30000,"unread_bytes":842,"tty":false}},
  "apps":{},"extensions":{}
}
```

The bindings `ctx` and `vis/ctx` replace the whole view before each block.
Keep required collections as empty maps. Omit absent optional domains. A null
in the full runtime schema is a value only where explicitly allowed. Validate
the entire candidate before publishing it. On failure do not execute the block
or reuse a revoked grant. Validate permissions at use, not from a snapshot.

Extension calls get `{"session":{"id":"s1"}}` by default when session-bound;
otherwise omit `session`. Add `scope` only for an allowed, bound call. No roots,
access, other extensions' data or pending replies by default. Allow only declared
call metadata. Bind per call, including concurrent futures. Clear on return,
error and cancel. Hooks cannot overwrite built-ins. Test the Rust SDK and both
runtime SDKs with the same positive and negative fixtures.

## 2. Resolve a shell by ID, never by log path

Reuse `Tasks` in `crates/gateway/vis-tools/src/shell.rs`, its handle checks and
log reader. `t307` is the task ID, not a PID, user alias or bearer token.
Check session, namespace, origin and ownership on **every** operation. Do not
fall back to aliases. Never reuse an ID while a record or log is addressable.
Keep log location private to the host. Remove `log_path`, root, path and log
handles from all context rows, overflow summaries and finish events. Retire
log-only filesystem grants after checking other consumers.

Proposed bindings on the existing shell service, not a second registry:

```py
sh = await bash.get("t307")
print(await sh.logs(offset=1024))
await sh.wait()
```

```clojure
(def sh (bash/get "t307"))
(bash/logs sh {:offset 1024})
(bash/wait sh)
```

- `list` discovers available IDs. `get` returns a scoped handle. `logs` pages by
  byte offset. `send`, `wait` and `cancel` use the existing lifecycle.
- `cancel` requests a stop. Remove the running row only once terminal. Emit one
  finish event with ID and exit or terminal reason, not a log tail.
- `remove(id)` is explicit and destructive. Refuse live tasks, including ones
  still stopping. For a terminal task remove the record and owned log under
  retention rules. Report retention refusal or partial failure; make retry safe.
  Invalidate old handles. A repeated remove must not affect another task.
- After restart, distinguish an unavailable process from retained logs. Never
  signal a new process through a stale handle. Test expiry and missing logs.
  Hiding or folding a shell row never cancels a task or deletes a log.

## 3. Build cheap snapshots

The gateway serializes updates to one typed state per session. The engine is
pure: no storage, shell or clock access. Capture a consistent revision for each
block or request. Share unchanged domains, not serialized copies of full CTX.

```rust
// Sketch. Revision and cache keys stay off the wire.
struct Domain<T> { revision: u64, value: Arc<T> }
struct PromptState {
    base: Arc<View>,                 // stable prefix actually present
    visible: Option<Arc<View>>,      // None means unknown, not empty
    pending: Option<Prepared>,       // scoped to one request attempt
}
```

| Owner | Invalidate on |
| --- | --- |
| Session, project, environment | create, project change, reload; sample clock separately |
| Filesystem and access | atomic policy change or reload; invalidate affected projections and caches |
| Scope, budget | block start, measured usage, compression or limit change |
| Shells | start, output, cursor move, time bucket, finish, removal |
| Council, agent, goal, apps | owner update, acknowledgement, close, archive or deletion |
| Extensions | turn start, explicit invalidation, disable, unload or changed authorization |

Reuse store facts and worker authority. Read extension facts once per refresh,
not per consumer. A successful provider refresh **replaces** its own map; it is
not a merge. Distinguish an empty result from a failed read. Never turn a failed
read into a successful empty snapshot. On loss of authority invalidate first,
then rebuild or stop. Drop stale results from older concurrent refreshes.

## 4. Keep model input small

Keep snapshots, changes and delivery receipts structured inside the gateway.
Render short lines only at the model boundary. For example:

```text
Context: ~/vis · macOS · bash · Rust · git
Shell · t307: cargo test -j2 · idle 30s
Shell · t307: idle 60s
Shell · t307: finished · exit 0
```

A rebuilt prefix replaces stable facts. A state frame replaces the dynamic view
in its scope, even when empty. A delta changes only the named fields. Translate
removals to plain text, e.g. `Goal cleared` or `Access to lib revoked`. Never
recover facts from these lines. Compare rendered costs, not the size of internal
JSON. Keep relevant restrictions such as a read-only project. Omit UUIDs, clock, counters, offsets, paths to logs,
empty maps, defaults, full policy and facts already present in message headers.
A stable field change rebuilds the prefix and invalidates its cache key.

Start with a 30 s shell threshold. Report idle crossings at 30, 60, 120, 300,
600 and 1800 s, and clear stale idle after output. Show command once, bounded
and redacted. Do not stream uptime. Report budget crossings at 50, 70, 80, 90
and 95 percent of the compression threshold and clear after recovery. Keep
urgent warnings. Preserve existing overflow limits and indicate hidden counts.
Choose final thresholds from trace measurements. Do not hide required actions.

Keep one-shot events separate, e.g. a shell exit. Use
existing delivery IDs internally. A snapshot never fires events. Preserve the
Council queue and reply rules. A fold does not acknowledge delivery.

## 5. Diff and delete

Use RFC 7396 JSON Merge Patch **internally** on the compact dynamic view. Reserve
`null` there for deletion. Omit unknown values or encode an explicit typed status.
Arrays replace as a whole; use keyed maps for entities. Prune empty domains
before diffing. An empty change sends nothing. Compare the encoded costs of
a delta and a replacement, including headers; choose the cheaper valid form.
Use a deterministic cheap estimate online. Compare actual token counts offline.

Reference diff for object roots, suitable as a test oracle:

```py
import json

def diff(old, new):
    out = {}
    for key in sorted(old.keys() | new.keys()):
        if key not in new:
            out[key] = None
        elif key not in old:
            out[key] = new[key]
        else:
            a, b = old[key], new[key]
            if isinstance(a, dict) and isinstance(b, dict):
                change = diff(a, b)
                if change:
                    out[key] = change
            elif json.dumps(a, sort_keys=True) != json.dumps(b, sort_keys=True):
                out[key] = b
    return out
```

Compare JSON types recursively in production, including inside arrays. Track
changed domains by revision before walking keys. A removed domain is dirty too.
Do not treat lack of a change notification as proof of absence.

| Transition | Merge patch if selected |
| --- | --- |
| Clear one field | `{"shells":{"t307":{"idle":null}}}` |
| Remove one of two tasks | `{"shells":{"t307":null}}` |
| Remove last task | `{"shells":null}` |
| Goal cleared and app closed | `{"goal":null,"apps":{"a1":null}}` if another app remains |
| Extension withdraws a fact | `{"extensions":{"git":{"branch":null}}}` if siblings remain |
| Clear all dynamic state | replacement `State: {}`; **not** `Delta: {}` |

Deletion starts at the owner. Never expose a generic `del ctx` that can mutate
host policy. On root removal revoke grants and clear references in one publish.
On extension unload drop its namespace. On note deletion, archive, goal clear,
agent detachment or acknowledgement remove stale fields from every eligible
view. A projection can hide data without deleting the resource. Re-adding an ID
must not resurrect old fields. Tombstones belong to delivery, not runtime state.

A delta is not erasure of prior messages. For revoked or sensitive facts, exclude
old context frames from future requests and invalidate affected cache entries,
checkpoints and pending drafts before sending. Rebuild from authorized facts.
If the product requires deletion from stored history, use the separate retention
and deletion path, including summaries. Never promise to retract sent content.

## 6. Restore the visible base after folding

Use the idea from `bdb34fab3` (restating state after transport folds), not its
old implementation. Reuse `Standing`, `Checkpoint` and prefix checks in
`vis-engine/src/cache.rs` and `cache/stored.rs`. Keep structured frame metadata
with transcript steps. Never parse instructions, user JSON or gist text as state.

```text
prepare(attempt, history, snapshot):
    messages = final_projection(history)      # folds, cache, trimming, replay
    visible = restore_matching_prefix(messages)
    current = project_dynamic(snapshot)
    if visible is unknown: update = State(current)
    else if visible == current: update = none
    else: update = cheaper(Delta(diff(visible, current)), State(current))
    stage(attempt, messages, update, pending_events)
```

Validate the final outbound frame list. If the provider trims again, reproject
before send. Commit the baseline and acknowledge only the events actually
included when that attempt is confirmed sent. Discard unsent drafts. Do not
let a late callback overwrite a newer baseline. On ambiguous delivery rebuild
from the next actual prefix; deduplicate events by ID where possible.

- Normal path: reuse the visible view when the prefix matches. No full history
  scan. Keep checkpoints at turn and provider cache boundaries. Add bounded
  intermediate checkpoints only if replay measurements justify them.
- Validate session, projection policy, route, authorization generation and
  exact ordered prefix including fold ledger. A changed prefix invalidates its
  dependent checkpoints. Replay only surviving structured frames after the
  latest valid checkpoint. Unknown base means replacement, not an empty diff.
- On restart, ignore dead shell frames and stale handles. If saved state is
  missing, damaged or from an incompatible format, rebuild; no second reader.
  Reuse caches only when safe. Bound memory and evict with the session.

Internal test data, not prompt text. Trace based on `t307` (sleep 73 s). Test the following with a fake clock:

```text
i10-i11   no shell frame
i12       Delta: {"shells":{"t307":{"cmd":"sleep 73","idle":30}}}
i13-i14   no frame
i15       Delta: {"shells":{"t307":{"idle":60}}}
i16       no frame
i17       Delta: {"shells":null}   Event: {"finished":{"t307":0}}
```

These are candidate patches, not mandatory choices over smaller snapshots.
With a known empty dynamic base, fold i12–i14 while keeping the i15 patch.
Replay yields idle without command. Repair with `{"shells":{"t307":{"cmd":"sleep 73"}}}`
or replace the dynamic view. Fold only i13–i14: send no repair. Fold the
removal after exit: repair any stale live row without repeating the event.

## 7. One implementation per responsibility

Before editing, list each producer, reader, cache and deletion path. Start with
these owners. Record the replacement and removal in the same change.

| Location | Keep or replace |
| --- | --- |
| `vis-gateway-core/src/store/context.rs`, gateway `store/context.rs`, `view_store.rs` | Load typed facts; remove competing formatters and stale saved overlays |
| Gateway `host/runtime.rs`, `host/extensions/package/session.rs` | Assemble once; apply allowlists; no callback per projection |
| `vis-engine/src/context.rs` | One projector, one differ, one renderer; retire unused boundary helpers and pointer renderer |
| `vis-engine/src/transcript.rs`, `fold.rs`, `cache.rs` | One visible-state replay and checkpoint policy |
| Gateway `turns.rs`, `turns/goals.rs`, `store/restart.rs` | One prepare/send path; replace shell draft/reset, budget text and goal snapshots; retain behavioral rules |
| `vis-tools/src/shell/context.rs`, `native/session/shell_context.rs` | Sample facts and queue events; retire the separate model-visible sent baseline |
| Runtime packages, Rust SDK, TUI, Companion, manual | Consume shared fixtures and the new wire; no local diff or alternate path spelling |

Build in dependency order: fixtures and failing regressions, canonical state,
shell ID service, projections, diff, replay, consumers, then cutover. Test the core
runtime and external packages together with Vis. Push external changes first,
pin their exact commits, regenerate with `cargo run --bin vis-gen` and ship one coordinated change.
Do not ship intermediate dual paths. Keep the comparison harness test-only.
Rollback the matched set, not one reader. Document user migration and any
non-recoverable old cache entries. Never delete user logs as a migration step.

## 8. Acceptance gates

Each box needs evidence in the change. A helper unit test alone is not proof
that production uses it. Start every visible bug with a failing regression.

- [ ] **Contract:** shared fixtures pass schema validation, both session peers,
  extension bindings and affected clients. Reject extra fields, malformed and
  dangling grants, alias collisions and cross-session reads. Verify a sessionless
  call after and alongside bound calls. No filesystem in extension calls.
- [ ] **Deletion:** cover every row in section 5, nested removal, last item,
  remove then recreate, revoked access, unreadable source, delayed refresh,
  restart and a fold hiding a removal. No stale keys in runtime, prompt replay,
  inspector or future authorized cache hits. Verify no resource deletion on hide.
- [ ] **Shell:** run start, list, get, paged logs, send, wait, cancel, finish,
  remove, retention refusal, concurrent exit, overflow and restart on both peers.
  Test wrong owner, recycled alias, stale handle and no path in any projection.
- [ ] **Properties:** at least 10,000 seeded state transitions and 1,000 seeded
  histories with folds, deletes, type changes, Unicode, `/`, `~`, arrays and
  empty maps. Check `apply(A,diff(A,B)) == B`, idempotence, no-op silence and
  replay plus repair equals fresh projection. Use an independent RFC 7396
  applier. Save failing seeds and minimized fixtures. Check raw null separately.
- [ ] **Real path:** capture final requests at a fake provider through the real
  gateway and both runtimes. Replay the t307 trace, active goal, extension unload,
  child budget and Council reply. Inspect final bytes, not just internal structs.
  Confirm unchanged iterations emit zero context bytes. Test fold before/after
  add and delete, nested folds, compression, provider switch, turn resume,
  corrupt checkpoint, retry, cancellation before send and failed transport.
- [ ] **Performance:** compare the same recorded workloads against the pinned
  baseline, pointer patches and merge patches. Report bytes, actual tokens per
  model, prefix reuse, p50/p95 projection and recovery time, memory and storage.
  Include idle, busy, 16+ shells and long folded histories. Require fewer total
  context tokens on the t307 and long-running traces, no repeated stable prefix
  on ordinary updates and no history scan or full CTX clone on a warm no-op.
  Explain any regression before merge. Keep one winning format only.
- [ ] **No duplicates:** inspect production call sites and search for old paths,
  headers, renderers, sent baselines and fallback readers. Each remaining match
  must be a migration note, negative test or unrelated API. Assert one dynamic
  frame at most per request, one owner per fact and no duplicate finish event
  after confirmed delivery. Verify with cache on and off.
- [ ] **Integration:** run affected Rust packages with `cargo test --locked -j2`,
  runtime suites and SDK conformance, TUI tests, Companion typecheck and affected
  tests, manual checks and `.github/scripts/check`. Run platform-specific shell cases on
  supported platforms. Report skipped checks and pre-existing failures separately.
  No snapshot rewrites to mask regressions. Attach trace and benchmark results.
