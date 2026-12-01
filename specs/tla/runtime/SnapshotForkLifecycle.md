# Snapshot and fork lifecycle

**Today: FAIL.** DELETE, fork readiness, and revision selection have counterexamples. The bounded proposal checks a separate host catalog protocol; it does not approve an implementation.

## Code map

Paths in this table are under `src/com/blockether/vis/internal/`.

| Model action | Code | Step |
|---|---|---|
| `SaveAdmit`, `SaveLock`, `SaveSpill`, `SaveDefs`, `SaveDefsFail` | `loop/python_exec.clj:931–954`; `python/env.clj:2400–2430,2475–2557,2697–2703`; `paths.clj:350–371` | After a block, check the guest handle before the file lock; check it again inside the outer checkpoint lock. Write spill before defs. The model splits those writes and includes a failure before defs replacement. |
| `CheckpointSpill`, `CheckpointDefs`, `CheckpointSkip` | `python/env.clj:2624–2664,2690–2720` | Still under the lock, check disposal and mirror the live files into the turn slot. The next block of the same turn can replace that slot. |
| `ForkRow`, `ForkMap`, `ForkSelect`, `ForkCopySpill`, `ForkCopyDefs` | `gateway/state.clj:9456–9511`; `persistance/sqlite/core.clj:6959–6993`; `python/env.clj:2585–2664,2800–2839` | Commit a new DB row. Read the destination turn IDs and hold the remap. Then lock the two session IDs in order, select copied checkpoints, and mirror them before the destination live state. Turn paths use remapped IDs. Select the most recent checkpoint in the requested prefix. With no named checkpoint, only a whole fork can fall back to the legacy live state. Else the fork starts empty. |
| `EarlyOpen`, `ForkCopyFail`, `PublishFailedFork`, `StopDuringFork`, `StopDuringCheckpoint` | `gateway/server/turns.clj:230–249`; `gateway/state.clj:9489–9511`; `python/env.clj:2642–2664,2698–2714,2835–2839,2903–2925` | A DB-visible destination can open before copy. Copy can fail and the row can still be published. Gateway death leaves committed rows and previously replaced files, not a durable copy request. A new request gets a new ID. |
| `ChildRow` | `gateway/state.clj:9227–9266`; `persistance/sqlite/core.clj:6937–6941` | Council delegates a model-input checkpoint, not copied turn history or Python state. It does not call `fork-session-defs!`. |
| `Prune` | `loop/python_exec.clj:942–954`; `gateway/state.clj:10816–10857,11035–11048`; `python/env.clj:2733–2788` | Take the same file lock. Keep the recent turn window and the latest checkpoint before it. An archive can drop all turn files. Prune does not touch the live files. |
| `DeleteRow`, `Dispose`, `Clean` | `gateway/state.clj:10940–11003`; `loop.clj:458–477`; `python/env.clj:1592–1610,2565–2583` | Delete the DB row first. In the background, close the session (force disposal after the bounded turn-lock wait if necessary). Under the file lock, delete the live files and turn files. |
| `RestoreDefs`, `RestoreSpill` | `loop/environment.clj:842–848`; `python/env.clj:2842–2925` | A cold sandbox reads live defs and runs the guest restore. Then the host reads the spill index and the values for lost names. It does not take the file lock. |

## Findings and traces

1. **A fork can recreate a deleted session's files.** `ForkRow(1,2,1) → ForkMap → DeleteRow(2) → Dispose(2) → Clean(2) → ForkSelect → ForkCopySpill`. The DB commit and file copy are separate (`gateway/state.clj:9489–9510`). Pause only after the destination turn map is evaluated at `:9505–9508`, before the file locks; an earlier pause can leave an empty map. The DB-backed list can see the new row without waiting for fork publication (`gateway/server/sessions.clj:378–394`; `persistance/sqlite/core.clj:2158–2178`). The DELETE route parses the ID and starts teardown (`gateway/server/sessions.clj:810–815`). Teardown can finish before the fork takes the locks (`gateway/state.clj:10940–10955,10984–11003`). The fork does not recheck the destination row under those locks (`python/env.clj:2812–2834`). It writes turn files and spill anew. This is file resurrection, not proof that the DB row returns.
2. **Restore can mix generations without a write failure.** `SaveAdmit → SaveLock → SaveSpill → RestoreDefs(1) → RestoreSpill`. In the stress profile, a second Vis process opens the same session and uses the same snapshot directory (`paths.clj:288–317`). Pause the writer after it replaces the spill index and before it replaces defs (`python/env.clj:2426–2429,2551–2555`). The reader reads old defs and the new index; a large value that kept the same name can now bind the new bytes (`python/env.clj:2849–2873,2903–2911`). The code looks up the name and uses the digest from the current index, not a digest tied to the defs it read. The guest binds that name directly (`vis-python-runtime` pin `6f482ae`, `resources/vis-python/vis_snapshot.py:193–214,245–249`). The small profile does not claim that a normal local restore runs concurrently with its own turn.
3. **A failed defs replace can leave a torn fork even under both locks.** `SaveAdmit → SaveLock → SaveSpill → SaveDefsFail → CheckpointSpill → CheckpointDefs → ForkRow(1,2,2) → ForkMap → ForkSelect → ForkCopySpill → ForkCopyDefs`. The concrete case uses one value with an unchanged lost name and new bytes, plus a helper change that requires a defs rewrite. If the temp defs write fails before the move, old defs stay (`paths.clj:350–371`). The spill index changed first, and persist catches the exception (`python/env.clj:2551–2557`). The outer checkpoint does not use a success result from persist before it mirrors the live files (`:2698–2714`). A later fork selects and mirrors that checkpoint (`:2817–2834`). No crash or second process is needed for this trace.

4. **The destination may open before its files are ready.** `ForkRow → EarlyOpen`. The row is visible before the file-copy call. `/run` checks DB existence and archive status, not fork readiness (`gateway/server/turns.clj:230–249`; `gateway/state.clj:8359–8363,9489–9511`). A cold restore with missing defs restores nothing (`python/env.clj:2903–2925`).
5. **A failed fork copy can be published.** `ForkRow → ForkMap → ForkSelect → ForkCopyFail → PublishFailedFork`. The catch in `python/env.clj:2835–2839` logs the error and returns. `gateway/state.clj:9510–9511` still registers the destination and publishes creation. A process stop is a different cut: it drops the volatile request without removing the row or rolling back already replaced files. For example, stop a legacy whole fork after copying spill and before copying defs. A later whole fork of that surviving row can copy the spill but no defs; this is an incomplete revision, not a mix of two nonempty revisions.
6. **DELETE can interrupt a separate restore.** `RestoreDefs → DeleteRow → Dispose → Clean → RestoreSpill`. The reader can have old source text when the spill path disappears. `RestoreKeepsSpill` records the loss in this fixture; it does not claim that a deleted session must finish restoring. The proposal instead returns a deleted result if DELETE wins before restore completion. See `python/env.clj:2578–2582,2849–2873,2903–2911`.

## Bounds and results

Today's profiles use three ordered turn slots, a recent window of one plus the carry checkpoint, and a zero-retention prune. Real retention is 50 (`python/env.clj:2722–2725`). Live starts at revision 2 and turn history starts with revisions 1 and 2 or no named checkpoints (legacy). Revision 3 is one in-flight source save; zero means absent. At most one save, one restore and one in-flight fork run. IDs increase on fork and are not reused. The small profile uses two IDs and excludes faults and independent restore. Stress uses three IDs, permits an independent read, fork/checkpoint stop and fork-copy failure. No fairness or liveness claim. Stuttering is allowed because a session can remain idle.

Checks use `vis_everystate.check(..., workers=1, diagram=False)` with deadlock checking on. Counts on failure cover only the search to that counterexample. The isolated checks select the named properties plus `TypeOK` from the indicated cfg. The source DELETE check excludes the known destination failure.

| Check | Verdict | Distinct / generated | Depth | ms |
|---|---|---:|---:|---:|
| `SnapshotForkLifecycle.cfg` | FAIL `DeleteWins` | 2,292 / 6,778 | 8 | 12.657 |
| `SnapshotForkLifecycle.adversarial.cfg` | FAIL `DestinationOpenReady` | 66 / 99 | 3 | 1.730 |
| Proposal catalog (cfg text below) | PASS, exhaustive | 4,136 / 18,810 | 15 | 25.297 |
| Small without destination `DeleteWins` | PASS, exhaustive | 20,948 / 79,218 | 21 | 120.995 |
| Stress `ForkOneSavePoint` only | FAIL `ForkOneSavePoint` | 494,161 / 2,160,800 | 12 | 2,829.926 |
| Stress `ForkComplete` only | FAIL `ForkComplete` | 486,153 / 2,120,943 | 11 | 3,315.011 |
| Stress `RestoreOneSavePoint` only, no write fault | FAIL `RestoreOneSavePoint` | 1,558 / 4,764 | 6 | 8.990 |
| Stress `RestoreKeepsSpill` only | FAIL `RestoreKeepsSpill` | 4,137 / 11,687 | 6 | 19.322 |
| Stress `DestinationOpenReady` only | FAIL `DestinationOpenReady` | 66 / 99 | 3 | 1.545 |
| Stress `DestinationPublishReady` only | FAIL `DestinationPublishReady` | 5,246 / 15,587 | 6 | 24.671 |
| Stress with two IDs: source DELETE, prune, independence | PASS, exhaustive | 202,157 / 981,611 | 22 | 1,218.590 |

| Mutant | Verdict | Distinct / generated | Depth | ms |
|---|---|---:|---:|---:|
| `CollectWithoutPin` | FAIL `ProposalPinsProtected` | 99 / 169 | 4 | 1.766 |
| `ForkWithoutDeleteEpoch` | FAIL `ProposalForkDeleteWins` | 252 / 567 | 5 | 2.111 |
| `ForkWithoutSourceLock` | FAIL `ForkOneSavePoint` | 3,912 / 12,151 | 9 | 20.386 |
| `OpenWithoutReady` | FAIL `ProposalReadyBeforeOpen` | 29 / 34 | 3 | 1.361 |
| `PruneWithoutLock` | FAIL `PruneKeepsInUse` | 306 / 666 | 5 | 2.966 |
| `SaveWithoutDeleteEpoch` | FAIL `ProposalSaveDeleteWins` | 187 / 383 | 5 | 2.197 |
| `SaveWithoutDisposedCheck` | FAIL `DeleteWinsSource` | 966 / 2,540 | 7 | 6.015 |
| `VerifyWithoutArtifactCheck` | FAIL `ProposalCommittedComplete` | 9 / 10 | 3 | 1.482 |

Each original-module control passed with its mutant's exact cfg. Legacy controls each covered 20,948 distinct states (79,218 generated, depth 21); proposal controls each covered 4,136 (18,810 generated, depth 15). Each mutant removes one guard. `ForkWithoutSourceLock` copies source spill before the corresponding defs write; `PruneWithoutLock` removes a selected turn; `SaveWithoutDisposedCheck` writes after source cleanup. `CollectWithoutPin` reclaims a revision still pinned by a reader or fork; `ForkWithoutDeleteEpoch` and `SaveWithoutDeleteEpoch` publish past DELETE; `OpenWithoutReady` opens a pending destination; `VerifyWithoutArtifactCheck` accepts a candidate with mismatched source and value revisions.

To reproduce the proposal check, pass this cfg text to `check` on the same module:

```cfg
INIT ProposalInit
NEXT ProposalNext
CONSTANTS
    SessionCount = 2
    LastTurn = 3
    Keep = 1
    Stress = FALSE
    Faults = FALSE
INVARIANT ProposalTypeOK
INVARIANT ProposalCommittedComplete
INVARIANT ProposalPinsProtected
INVARIANT ProposalRefsProtected
INVARIANT ProposalSaveDeleteWins
INVARIANT ProposalForkDeleteWins
INVARIANT ProposalReadyBeforeOpen
INVARIANT ProposalForkIndependence
```

## Assumptions and limits

- `SandboxPersistence` owns serialization, delta decoding, empty state markers, limits, and guest data transfer. The model uses a nonempty defs file and one spill value with a stable name. It excludes temp-file recovery, OS/power loss, other process-death cuts, digest collisions, and individual spill read/write failures other than the selected defs replacement fault. Generation labels stand for changed bytes, not a version field in today's files.
- `SessionTurnRuntime` owns turn admission, cache identity, and guest close. This model checks a per-block save with the outer checkpoint lock; it does not treat the inner persist call as an independently callable writer. Source delete checks begin after successful file cleanup. They do not prove teardown succeeds or completes on time.
- `PruneKeepsInUse` covers only a turn selected under the fork lock. A transcript row or an admitted fork before file selection does not pin a checkpoint. Archive/prune can win before selection; the model then selects from the files that remain. Live restore is not a turn-prune property; DELETE loss is checked separately. Prune and file writers share a lock within one gateway. Stress adds a second-process reader only, not a second-process writer, pruner, or deleter. The current lock is a process-local `ConcurrentHashMap` of locks (`python/env.clj:2475–2493`).
- Hard links share data. The current writers create a temporary file and replace the path, or unlink the path; they do not edit the linked file in place (`paths.clj:350–366`; `python/env.clj:2398,2423–2429,2585–2622`). This model checks independence of destination data across source save, prune, and delete. It excludes outside in-place writers and does not prove that destination and source use distinct inodes.
- `CouncilChildTurn` owns child admission and handoff. A child starts without inherited sandbox files in this model. Extension-managed child deletion, parent cascade bookkeeping, and the `.vissnap` import/export format are outside this model.

## PROPOSAL: one persistence contract

The names and ownership boundary follow [the shared vocabulary](../VOCABULARY.md).

- **Required for Python, Babashka, JavaScript and TypeScript:** save named helpers as native-language source files. Keep originals independently of compiled output (for example, retain original TypeScript). After worker replacement or fork, each supported helper must be callable, readable at its saved source, and marked restored. Opaque-only snapshots are not a production implementation. An explicit user opt-out, if provided, must not claim persistence or fork-restore support.
- `SandboxPersistence` owns encoding, capture, owner and outcome checks, and replay. The `SnapshotManifest` identifies the `RuntimeId`, `FormatId`, `FormatVersion`, `SnapshotRevision`, bounded inventory of names and kinds, import and dependency records, source path/encoding/byte length/digest, and value codec and artifact references. Adapters define supported captures, ordering, aliases and collision rules: for example, Babashka namespace/dependency forms before definitions; JS/TS original module and dependency/compiler settings before dependent helpers. Restore required values in declared dependency order, or give the affected helper an omission reason. Do not replay arbitrary prior blocks. Replay under current sandbox policy. Never implicitly cross runtimes or formats; require a compatible reader or explicit migration.
- A host-only commit verifies staged immutable artifacts, paths, byte counts and digests before publishing the `SnapshotRef` for a live or turn slot. The guest cannot change that reference. An empty inventory commits a new empty revision, never an old-name fallback. The turn slot uses the persisted turn ID, `TurnSlot`, not `TurnRunKey`. A save publication checks the expected revision, `SessionEpoch`, the current `EffectOwner` (`SessionId`, `TurnRunKey`, `InvocationId`, `WorkerGeneration`), and the block outcome. Ordinary errors may publish a verified candidate only when the adapter explicitly supports settled partial state and reports `partial`; canceled or timed-out work may not publish. Before the next save, recover from the last committed revision or discard tainted changes with isolation. Report committed, unchanged, partial, refused, failed or unavailable separately from block execution; include the selected revision and bounded per-name reasons, not values or secrets. Faults before selection keep the last complete reference. Missing/unverifiable manifest yields a checkpoint-wide error, with per-name reasons only for independently verified inventory.
- `SnapshotForkLifecycle` owns host selection, readiness, pins, and the durable delete fence. At DB admission, atomically select the exact retained turn `SnapshotRef`, take a durable `SnapshotPin`, and create a hidden pending destination with a request identity. A no-block turn can resolve to its explicitly mapped preceding revision. A pruned/missing reference returns unavailable, never arbitrary live or older state. Pin every retained prefix entry copied to remapped destination IDs. Retry of the same request reuses the same pin and selection. Publish all destination references and readiness in one catalog transaction; until then the destination cannot cold-open or appear as ready. A source DELETE after admission does not revoke a separate independent fork's pin. Destination DELETE atomically clears visibility and references and advances `SessionEpoch`; a stale save or fork copy must not publish. Retries and staging cleanup are idempotent. Ready forks own their references to immutable artifacts, not mutable paths. Council handoff is not runtime inheritance.
- Prune removes catalog references, not pinned bytes. GC may reclaim a revision only when no live/turn reference, restore/fork pin, or staged writer owns it. A restorer pins one revision through completion or confirmed abort and never substitutes another. A dead gateway can leave durable pins temporarily; recovery either resumes the same fork intent or aborts it and releases its pin. Leave temporary objects unreachable until cleanup. This proposal targets **gateway process death only**: verified files must be complete and durable against gateway death before catalog publication; the catalog transaction orders ref/Ready/delete changes, and GC is serialized against root/pin changes. OS/power durability, filesystem proof, distributed orphan-lease detection and retry keys across clients still require implementation and tests.

### Checked proposal scope

`ProposalInit` / `ProposalNext` use two sessions, two `SnapshotRevision` values, one `TurnSlot`, one save, one open, one fork with repeatable staging, and one stop/recovery. The model admits a matching or mismatched candidate and checks the verification gate. DELETE, prune and GC can run while the gateway is down. `PStop` loses staged execution but preserves verified artifacts, catalog refs and pins; `PRecover` drops the dead reader after confirmed death. Source prune can run before or after admission. The fork becomes ready only with the pinned image and survives later source changes. The model does not prove liveness, arbitrary copy sets, a proposed fork-of-fork with multiple pins, general owner/expected-revision CAS across two admitted save writers, adapter replay, or physical storage ordering. The fixed `EffectOwner` and the one admitted writer isolate the DELETE guard, not stale-invocation protection. The manifest uses the shared runtime and format fields, with one compatible identity in this profile. `SandboxPersistence` owns the latter checks.

Before shipping any adapter, run the same conformance cases: native source save, cold restart, redefinition/deletion/empty commit, per-name partial restore, dependency ordering, turn fork/fork-of-fork independence, timeouts followed by another save, runtime/format mismatch, digest/byte errors, and the publication/DELETE/recovery cuts above. Use Lazytest barriers and fault injection for the current counterexamples rather than sleeps. Neither the checker nor source review ran these integration cases.
