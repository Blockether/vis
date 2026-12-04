# Snapshot and fork lifecycle

Both baseline configurations and the prune-wait profile pass. The separate proposal checks a host
catalog protocol; it does not approve an implementation.

## Code map

Paths below are relative to `src/com/blockether/vis/internal/`.

| Model action | Code |
|---|---|
| `SaveLock`, `SaveCommit`, `SaveAbort` | `python/env.clj:2627-2638`; `session/checkpoint.clj:61-63,211-249,261-285`. Stage source and values as one revision. Atomically select both refs, or retain the prior refs on failure. |
| `ForkRow`, `ForkCommit`, `ForkRollback` | `gateway/state.clj:9636-9664`; `persistance/sqlite/core.clj:6968-6971,7135-7138`. The copy callback runs inside the row transaction. A failed callback rolls back the row. The gateway cleans staged files on failure and announces the destination only after success. |
| `ForkSelect`, `ForkCopySpill`, `ForkCopyDefs` | `python/env.clj:2750-2789`. Hold both snapshot locks in session ID order. Reject a tombstoned source or target. Reject a pruned ID after the last usable checkpoint in the requested prefix. A whole fork can use live state only with no turn snapshots or prune history. Publish one target catalog. |
| `FenceDelete`, `Dispose`, `Clean` | `gateway/state.clj:11148-11172` fences after DB deletion and before scheduling teardown. `python/env.clj:2583-2593`; `session/checkpoint.clj:186-192` keep the tombstone while removing the files. The model assumes the initial fence write succeeds. |
| `RestoreDefs` | `session/checkpoint.clj:287-293`; `python/env.clj:2888-2907`. Read and materialize one selected revision; replay uses those bytes after unlock. |
| `Prune`, `LockPrune` | `gateway/state.clj:10980-11021`; `loop/python_exec.clj:998-1007`; `python/env.clj:2648-2689`. Read the turn list after taking the snapshot lock. Keep the retention window and the last checkpoint before it. Record pruned IDs in the catalog under the same lock. |

A pending DB row is not an open session. A staged artifact is not a selected
revision. The stress profile permits independently scheduled catalog cleanup.
It does not assert that a second SQLite writer can commit through a held write
transaction. A process stop before DB commit cannot expose the row; artifact
reclamation after a hard process stop is outside the model. The rollback step
models the observable state after usual cleanup, not disk reclamation after a
crash. The save-point fixture has two nonempty revisions and can start with
legacy files. It does not cover all policies for empty source. The stress fixture also
starts with one pruned catalog ID absent from the DB remap. This is a catalog
input, not a claim about how the DB lost a row. The gap check examines only
requested IDs (`python/env.clj:2756-2769`); the fallback check requires the
entire history to be empty (`:2775-2781`). `IgnorePruneHistory` changes only
the second check.

The prune-wait profile lets SQLite admit one more turn before or after pruning
reads the list under the lock. The new turn has no checkpoint yet. The
`ReadCutBeforeLock` mutant reads before the wait and can keep a checkpoint that
should be pruned. A fork at that turn would succeed instead of reporting
`checkpoint-pruned`.

## Bounds and results

The small profile uses two sessions, three turn slots and no injected copy
failure. The stress profile uses three sessions, three turn slots, a child
row without copied state and explicit aborts. The model keeps one pending fork
and one restore. Invariants check readiness, visible revisions, deletion,
fork independence and prune exclusion, not general progress.

| Configuration | Verdict | Distinct states |
|---|---|---:|
| `SnapshotForkLifecycle.cfg` | PASS, exhaustive | 16,435 |
| `SnapshotForkLifecycle.adversarial.cfg` | PASS, exhaustive | 1,947,380 |
| `SnapshotForkLifecycle_PruneWait.cfg` | PASS, exhaustive | 10 |

| Mutant | Expected invariant failure |
|---|---|
| `CommitWithoutReady` | `DestinationPublishReady` |
| `ForkFromTombstone` | `NoTombstonedCopy` |
| `ForkWithoutSourceLock` | `ForkOneSavePoint` |
| `IgnorePruneHistory` | `NoFallbackAfterPrune` |
| `IgnorePrunedGap` | `NoPrunedGapCopy` |
| `PruneWithoutLock` | `PruneKeepsInUse` |
| `ReadCutBeforeLock` | `PruneUsesLockedTurnList` |
| `SaveWithoutTombstoneCheck` | `NoTombstonedSave` |

The cases below are in `faults/`.

| Case | Expected invariant failure |
|---|---|
| `CollectWithoutPin` | `ProposalPinsProtected` |
| `ExposePendingRow` | `DestinationOpenReady` |
| `ForkWithoutDeleteEpoch` | `ProposalForkDeleteWins` |
| `OpenWithoutReady` | `ProposalReadyBeforeOpen` |
| `SaveWithoutDeleteEpoch` | `ProposalSaveDeleteWins` |
| `VerifyWithoutArtifactCheck` | `ProposalCommittedComplete` |

Run `bin/check-tla --only SnapshotForkLifecycle`.

## PROPOSAL: one persistence contract

The names and ownership boundary follow [the shared vocabulary](../VOCABULARY.md).

- **Required for Python, Babashka, JavaScript and TypeScript:** save named helpers as native-language source files. Keep originals independently of compiled output (for example, retain original TypeScript). After worker replacement or fork, each supported helper must be callable, readable at its saved source, and marked restored. Opaque-only snapshots are not a production implementation. An explicit user opt-out, if provided, must not claim persistence or fork-restore support.
- `SandboxPersistence` owns encoding, capture, owner and outcome checks, and replay. The `SnapshotManifest` identifies the `RuntimeId`, `FormatId`, `FormatVersion`, `SnapshotRevision`, bounded inventory of names and kinds, import and dependency records, source path/encoding/byte length/digest, and value codec and artifact references. Adapters define supported captures, ordering, aliases and collision rules: for example, Babashka namespace/dependency forms before definitions; JS/TS original module and dependency/compiler settings before dependent helpers. Restore required values in declared dependency order, or give the affected helper an omission reason. Do not replay arbitrary prior blocks. Replay under current sandbox policy. Never implicitly cross runtimes or formats; require a compatible reader or explicit migration.
- A host-only commit verifies staged immutable artifacts, paths, byte counts and digests before publishing the `SnapshotRef` for a live or turn slot. The guest cannot change that reference. An empty inventory commits a new empty revision, never an old-name fallback. The turn slot uses the persisted turn ID, `TurnSlot`, not `TurnRunKey`. A save publication checks the expected revision, `SessionEpoch`, the current `EffectOwner` (`SessionId`, `TurnRunKey`, `InvocationId`, `WorkerGeneration`), and the block outcome. Ordinary errors may publish a verified candidate only when the adapter explicitly supports settled partial state and reports `partial`; canceled or timed-out work may not publish. Before the next save, recover from the last committed revision or discard tainted changes with isolation. Report committed, unchanged, partial, refused, failed or unavailable separately from block execution; include the selected revision and bounded per-name reasons, not values or secrets. Faults before selection keep the last complete reference. Missing/unverifiable manifest yields a checkpoint-wide error, with per-name reasons only for independently verified inventory.
- `SnapshotForkLifecycle` owns host selection, readiness, pins, and the durable delete fence. At DB admission, atomically select the exact retained turn `SnapshotRef`, take a durable `SnapshotPin`, and create a hidden pending destination with a request identity. A no-block turn can resolve to its explicitly mapped preceding revision. A pruned/missing reference returns unavailable, never arbitrary live or older state. Pin every retained prefix entry copied to remapped destination IDs. Retry of the same request reuses the same pin and selection. Publish all destination references and readiness in one catalog transaction; until then the destination cannot cold-open or appear as ready. A source DELETE after admission does not revoke a separate independent fork's pin. Destination DELETE atomically clears visibility and references and advances `SessionEpoch`; a stale save or fork copy must not publish. Retries and staging cleanup are idempotent. Ready forks own their references to immutable artifacts, not mutable paths. Council handoff is not runtime inheritance.
- Prune removes catalog references, not pinned bytes. GC may reclaim a revision only when no live/turn reference, restore/fork pin, or staged writer owns it. A restorer pins one revision through completion or confirmed abort and never substitutes another. A dead gateway can leave durable pins temporarily; recovery either resumes the same fork intent or aborts it and releases its pin. Leave temporary objects unreachable until cleanup. This proposal targets **gateway process death only**: verified files must be complete and durable against gateway death before catalog publication; the catalog transaction orders ref/Ready/delete changes, and GC is serialized against root/pin changes. OS/power durability, filesystem proof, distributed orphan-lease detection and retry keys across clients still require implementation and tests.

### Checked proposal scope

`ProposalInit` / `ProposalNext` use two sessions, two `SnapshotRevision` values, one `TurnSlot`, one save, one open, one fork with repeatable staging, and one stop/recovery. The model admits a matching or mismatched candidate and checks the verification gate. DELETE, prune and GC can run while the gateway is down. `PStop` loses staged execution but preserves verified artifacts, catalog refs and pins; `PRecover` drops the dead reader after confirmed death. Source prune can run before or after admission. The fork becomes ready only with the pinned image and survives later source changes. The model does not prove liveness, arbitrary copy sets, a proposed fork-of-fork with multiple pins, general owner/expected-revision CAS across two admitted save writers, adapter replay, or physical storage ordering. The fixed `EffectOwner` and the one admitted writer isolate the DELETE guard, not stale-invocation protection. The manifest uses the shared runtime and format fields, with one compatible identity in this profile. `SandboxPersistence` owns the latter checks.

Before shipping any adapter, run the same conformance cases: native source save, cold restart, redefinition/deletion/empty commit, per-name partial restore, dependency ordering, turn fork/fork-of-fork independence, timeouts followed by another save, runtime/format mismatch, digest/byte errors, and the publication/DELETE/recovery cuts above. Use Lazytest barriers and fault injection for the modeled races rather than sleeps. Neither the checker nor source review ran these integration cases.

## Context disposal check

`SnapshotForkLifecycle_DisposedSave.cfg` checks Python context disposal while the
catalog stays open and the owner and terminal gate stay current. One admitted
save stages a revision while the context is live. The dispose mark and the final
liveness check and catalog write use the same lock (`python/env.clj:1607-1608,2627-2630`;
`session/checkpoint.clj:242-244`). Capture and worker teardown do not hold this
lock. If disposal wins, the save keeps the previous revision.

`SaveWithoutDisposedLock` lets disposal occur after the final check but before
the write, as in the old code. `SaveWithoutDisposedCheck` removes the check but
keeps the lock. Both fail `NoPublishFromDisposedContext`.
