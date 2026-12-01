# SandboxPersistence

## Scope

The model follows one `SessionId` from a saved sandbox through a block, a checkpoint,
a gateway stop or worker replacement, and a fresh restore. It also checks a fork at an
existing turn checkpoint. A restore must not combine data from different saves. It
must not bring back a deleted or superseded binding from a committed save. It must
report failures and budget refusals. An old writer must not replace a newer save.

The baseline (`Atomic = FALSE`) describes current Python. The proposal branch is
not an implementation. A block can change globals before it returns an error or
reaches its wall limit. `BlockOutcome` records this, not a transaction in the guest.
A process stop before any durable publication can lose live changes. The model does
not promise to recover a deletion that never reached disk. A budget refusal can
retain a prior committed state only if it reports that refusal and rollback.

## Code map

| Step | Current code |
|---|---|
| `BlockOutcome`, `Capture` | `loop/python_exec.clj:722–765,903–954` gets the block result and calls the checkpoint, including on timeout. `python/env.clj:1718–1741,2495–2557,2690–2720` fetches snapshot text, retries an unusable delta once, and skips writes on a nil or over-limit result. The host drops a late guest reply; the guest does not write checkpoint files. |
| `StageLiveBlob`, `PublishLiveIndex`, `PruneLive`, `CommitLive` | `python/env.clj:2388–2429,2542–2555` writes each spill blob, replaces the name index, removes superseded blobs, then writes nonempty source if changed. A blank save removes source first. A spill transfer checks byte length, not content. A spill-only save can change the index without changing the source text or its memo. |
| `StageTurnBlob`, `PublishTurnIndex`, `CommitTurn`, `CollectTurn` | `python/env.clj:2585–2664,2690–2720` mirrors the live state to the turn: link/copy blobs, replace the index, replace the source, then collect unused files. `:2800–2834` copies the checkpoint into a fork. The live save, turn mirror, and fork share an in-process lock (`:2475–2493,2698–2714,2812–2834`). |
| `SuccessorSaves`, `LateCheckpoint` | `python/env.clj:1592–1651,2510–2512,2698–2704` marks a disposed context and rechecks it in the nested save. A timeout that retired the worker can renew the context without replay. |
| `Restart`, `ReadSource`, `RestoreAndReport` | `loop/environment.clj:802–808,842–864` restores into a lazy fresh sandbox before tool sync. `python/env.clj:2842–2925` reads source, obtains the guest report, and loads spills by the names in `:lost`. It does not take the writer lock. `:2106–2150` attaches name-level loss reasons to a later `NameError`. |

The runnable snapshot stores helper source, imports, and short literals. The end
of the snapshot holds pickle and omission metadata. At pinned `vis-python-runtime` `6f482ae`, see
`resources/vis-python/async_runtime.py:6022–6023,6269–6400,6439–6541,6613–6750`.
Pickles have a 1 MiB per-name limit and a 4 MiB total limit. `vis_snapshot.py:193–214`
selects spill candidates from the omissions: only text and bytes, up to 32 MiB for
one value and 128 MiB total (`python/env.clj:2370–2375`). The host source limit is
8 MiB (`:2357–2362`). The turn history bounds in code are separate (`:2722–2725`):
this model checks replacement of one retained checkpoint, not retention or turn
selection. `paths.clj:330–366` uses per-file atomic replacement where supported;
these calls do not force writes to storage.

## Bounds and assumptions

- One session, one existing turn checkpoint, two block revision IDs plus the
  initial revision, three `WorkerGeneration` labels, and one stop or restart.
  Four names represent one helper, import, saved variable, and spilled variable.
  Separate cases change all bindings, delete one, clear all, or inject one fault.
  The spill may remain under the same name when the helper changes.
- `snap` is a ghost source version, not a persisted commit ID. A blank live file is
  absent on disk; the same revision is represented by an empty marker for a turn.
  The model separates the blob write, index replace, source replace and collection.
  It combines cleanup of blobs that a new index does not reference. It assumes
  no digest collision and no background mutation between a spill descriptor and
  its byte transfer. It does not exhaustively model compression or object graphs.
- One serial host writer for the `SessionId`. A host stop kills the writer in the
  stop profiles. The independent-reader profile adds an unlocked reader of the
  same paths. It does not assert that the normal turn coordinator admits that
  overlap. Multiple writers to current Python, OS/power loss, and filesystems
  without atomic replacement are not covered.
- In the stale-writer profile, a delayed old checkpoint that has not entered its
  write section is presented after a successor save. The successor save is one
  macro step. The nested save check rejects the disposed context after the outer writer lock
  is acquired. This does not fence writes already admitted before disposal or
  establish a general generation guard. The separate proposal checks independent
  owner fields against a staged candidate.
- Missing imports, values and helper code can fail independently. The bounded
  ordinary replay case uses one failed helper; the whole-file error and size
  mismatch cases cover errors before per-name replay. The model does not check
  tool-name conflicts, side effects of restore, or native decoder failures.
- No fairness or liveness claim. `Done` is a valid terminal state after restore.

## Results

Standalone `vis_everystate.check`; counts are distinct/generated and times are
checker times on one local run. A failure stops exploration at the counterexample.
A diagnostic profile selects the stated cases, targets and invariant (plus
`TypeOK`) in the same model; it does not change model transitions. To repeat the
small original guard controls, use `Atomic = TRUE` and the stated cases with
`INIT Init` and `NEXT Next`. They are not checks of the expanded contract.

| Profile | Verdict | States | Depth | ms |
|---|---|---:|---:|---:|
| `SandboxPersistence.cfg` | FAIL `NoMixedRestore` | 87/105 | 8 | 6.1 |
| `SandboxPersistence.adversarial.cfg` | FAIL `NoSilentBudgetLoss` | 25/25 | 3 | 5.7 |
| `replace`, turn only | FAIL `NoMixedRestore` | 39/47 | 13 | 5.8 |
| `budget`, live only | FAIL `NoOldName` | 9/10 | 6 | 5.7 |
| `timeout`, live only | FAIL `NoTimedOutSave` | 16/17 | 7 | 5.8 |
| `readError`, live only | FAIL `RestoreFailuresReported` | 11/11 | 5 | 5.8 |
| `utf8`, live only | FAIL `RestoreFailuresReported` | 29/34 | 10 | 5.8 |
| `sourceWriteError`, turn only | FAIL `NoMixedRestore` | 15/15 | 15 | 5.9 |
| `concurrentRead`, live only | FAIL `NoMixedRestore` | 10/10 | 7 | 6.3 |
| `spillReadError`, report invariant | FAIL `RestoreFailuresReported` | 11/11 | 5 | 6.0 |
| `spillDefault`, report invariant | PASS | 42/54 | 15 | 6.1 |
| `stale`, `retired`; all invariants | PASS | 26/38 | 8 | 5.8 |
| `spillFetch`, `nameError`; report invariant | PASS | 132/180 | 15 | 5.7 |
| `empty`; all invariants | PASS | 54/78 | 15 | 6.4 |
| Original `Atomic = TRUE`; original 11 cases | PASS | 407/581 | 15 | 5.9 |
| Expanded proposal; all 23 cases | PASS | 249/297 | 11 | 6.3 |

Four existing integration tests pass: `session-defs-restart-test`,
`session-defs-spill-test`, `session-defs-fork-test`, and
`session-defs-compressed-limit-test` in `python/env_test.clj`. They cover normal
restore and retained last-good source, not a live gateway stop between writes.

| Mutant | Removed guard and failure | States | Depth | ms |
|---|---|---:|---:|---:|
| `NoLiveCommitFence` | Publish the live index early; `NoMixedRestore` (7 steps). | 52/63 | 8 | 6.0 |
| `NoTurnCommitFence` | Publish the turn index early; `NoMixedRestore` (12 steps). | 96/119 | 13 | 5.5 |
| `NoSpillEligibility` | Load a spill without source eligibility; `NoOldName` (9 steps). | 21/27 | 10 | 5.8 |
| `NoGenerationFence` | Accept a disposed writer after a successor save; `NoOldOverwrite` (4 steps). | 7/7 | 5 | 6.0 |
| `NoTimeoutFence` | Admit a timeout to the small publication profile; `NoTimedOutSave` (6 steps). | 15/17 | 7 | 5.9 |
| `NoReadReport` | Omit loss reasons after a source read error; `RestoreFailuresReported` (4 steps). | 11/11 | 5 | 6.2 |
| `NoBudgetNotice` | Omit the save refusal notice; `NoSilentBudgetLoss` (2 steps). | 3/3 | 3 | 6.2 |
| `NoRunFence` | Accept a candidate from another run in the same worker; `OwnerAndTimeoutFence` (3 steps). | 4/4 | 4 | 5.8 |
| `NoInvocationFence` | Accept a candidate from another invocation in the same run; `OwnerAndTimeoutFence` (3 steps). | 4/4 | 4 | 6.0 |
| `NoRevisionFence` | Ignore the expected live ref; `OwnerAndTimeoutFence` (3 steps). | 4/4 | 4 | 5.5 |
| `NoTimeoutIsolation` | Admit the next save before worker recovery; `OwnerAndTimeoutFence` (5 steps). | 8/8 | 6 | 6.0 |
| `NoGCPin` | Collect a pinned revision; `PinKeepsRevision` (7 steps). | 9/10 | 8 | 5.9 |
| `ReadCurrentRef` | Read the current ref instead of the pin; `ReadUsesPin` (8 steps). | 10/11 | 9 | 5.9 |
| `NoDurableReceipt` | Drop the receipt on gateway stop; `ReceiptSurvives` (5 steps). | 11/11 | 6 | 5.9 |
| `NoDigestCheck` | Trust a digest mismatch; `RestoreIsReported` (7 steps). | 9/10 | 8 | 5.9 |
| `NoNativeSource` | Publish helpers with missing native source; `RefsAreWhole` (3 steps). | 4/4 | 4 | 6.0 |
| `NoTurnRevisionFence` | Ignore the expected turn ref; `OwnerAndTimeoutFence` (3 steps). | 4/4 | 4 | 6.3 |

`NoSpillEligibility` uses the real blank-save write order to exercise the baseline
eligibility guard. The other six original mutants use the small atomic branch.
The ten added mutants exercise the expanded proposal. Each changes one guard or
its guarded effect. The original module passes under each mutant configuration.

## Findings in current Python

1. **Live restore can mix two saves.** Save helper `h1` and a large `blob1`. In the
   next block replace both, keeping the variable name `blob`. Stop the gateway
   after `PublishLiveIndex` and before `CommitLive`. The next sandbox reads `h1`
   but loads `blob2`; the source records an unsaved name, not a digest. The new
   index is already visible even if the old blob still exists.
   `python/env.clj:2414–2429,2551–2555,2842–2880,2903–2911`.
2. **A fork of an existing checkpoint can mix two saves.** Finish the live save;
   stop after `PublishTurnIndex` and before `CommitTurn`. A later fork copies the
   old checkpoint source and new spill index. The fresh sandbox can then load
   `h1` with `blob2`. `python/env.clj:2642–2657,2698–2714,2817–2834`.
3. **A rejected save silently retains an old binding.** Save `h1`, then delete or
   redefine it and add enough helper source to exceed the cap. `Capture` rejects
   the entire new snapshot; the previous one stays, and the block does not report
   the save refusal. Restart restores `h1`. This is a rollback with no notice,
   not a claim that a committed deletion was lost. The current regression test
   explicitly expects last-good state on rejection (`env_test.clj:1469–1515`).
   Code: `python/env.clj:2459–2469,2542–2557,2698–2719` and
   `loop/python_exec.clj:938–954`.
4. **A kept worker can persist the effects of a timed-out block.** A block can
   write a global, then reach its wall in Python code. If interrupt unwinds but
   does not retire the worker, the result has `:timeout? true` and the checkpoint
   still snapshots the changed globals. This violates the proposed timeout fence;
   it does not show that an older generation overwrites a newer committed save.
   `loop/python_exec.clj:154–179,722–765,931–954`.
5. **Whole-source failures do not produce name-level reasons.** After a valid save,
   fail `slurp`: the host logs at debug level and installs no restore report. A
   size refusal can skip restore without even that log: the save guard counts
   UTF-16 code units, the actual file is UTF-8, and restore checks byte length.
   For example, an otherwise valid snapshot with about 3 million CJK characters
   in helper source is below 8 MiB in code units but above that in file bytes.
   In both traces the fresh sandbox has no per-name report. The ordinary guest
   replay does report failed statements and unpickling per name, and a missing
   spill normally retains the guest's original unsaved reason.
   `python/env.clj:2549–2557,2892–2925`; `paths.clj:355–360`; pinned
   `async_runtime.py:6661–6716`.

6. **A failed source replace can leave an inconsistent turn.** `SourceWriteError`
   keeps revision 1 source after publishing revision 2's spill index. The outer
   checkpoint still mirrors both files, and a later fork loads `h1` and `blob2`.
   `paths.clj:350–371`; `python/env.clj:2551–2557,2698–2714,2817–2834`.
7. **An independent reader can mix versions without a stop.** Read source before
   the writer's index replace and read the spill after it. The reader needs
   access to the same paths; normal single-turn admission is not evidence that
   this overlap occurs. `python/env.clj:2475–2493,2551–2555,2842–2925`.
8. **A spill read exception can prevent the host from installing the report.**
   Fail `Files/readAllBytes` for a known lost name. The outer handler logs, but
   the sandbox has no per-name report. This differs from a missing file, which
   can preserve the original omission. `python/env.clj:2861–2886,2909–2925`.
9. **Spill-only defaults can fail before the spill is present.** A helper such
   as `def h(x=blob)` can be omitted even though `blob` eventually returns. The
   guest has already reported the failed helper and the host does not rerun it
   after unspill (`async_runtime.py:6673–6716` at pin `6f482ae`;
   `python/env.clj:2875–2890,2903–2911`). The report invariant passes: this is
   a dependency order limitation, not silent loss.

## PROPOSAL — Runtime persistence contract

### Adapter and manifest

This contract uses the [shared persistence vocabulary](../VOCABULARY.md).

Every production runtime must save named, source-defined helpers as files in its
own language. Python saves Python source; Babashka saves Clojure source with the
namespace and ordered definitions; JavaScript saves original JavaScript module
source; TypeScript saves original TypeScript source and records compiler options
and module resolution. A compiled artifact, VM image, or opaque blob is not a
substitute for source. An explicitly selected ephemeral experiment can keep only
live globals. It is not a production Runtime implementation and does not claim
restart, checkpoint, or fork support.

| Field | Contract |
|---|---|
| `SessionId`, `RuntimeId`, `FormatId`, `FormatVersion` | Host-selected identity and compatible reader. Mismatch gives an explicit incompatibility reason. Change the format only through a compatible reader or a verified migration. |
| `SnapshotRevision` | Immutable identity of a `SnapshotManifest`, distinct from a process generation. A published empty inventory is a new revision and never falls back to older names. |
| Binding inventory | Bounded list of names, kind (helper, import, variable), support or omission status, artifact references, dependencies, and import/module records. A complete inventory or tombstones suppress obsolete bindings. |
| Source artifact | Managed relative path, language, encoding, byte length, digest, and source range where applicable. A committed helper must reference verified native source. Keep original source even when a compiler also emits code. |
| Value artifact | Adapter-owned opaque data, with codec ID and version, byte length, and digest. No Python pickle, suffix, spill policy, or delta encoding appears in the shared contract. |

A compatible adapter restores supported helpers as callable and readable at their
original source, marks them restored, and reports unsupported captures, aliases,
values, imports and collisions by name. Define the supported dependency order:
load required values before re-creating dependent defaults when supported, or
report the missing dependency even if a later phase restores the value. Resolve
modules under the current sandbox policy. Do not replay arbitrary earlier blocks.
A retained verified inventory permits one reason per missing name. If the manifest
or its inventory cannot be verified, return a checkpoint-wide `unavailable`
result, with no fabricated names. Keep notices bounded and free of private values,
source text and secrets. Decode opaque data only in the selected runtime sandbox.

### Publication, receipt, and recovery

1. The adapter stages files; only the host can select a `SnapshotRef`. The host
   confines staging to its managed paths, checks runtime and format identity,
   exact bytes, lengths, digests and limits, and keeps artifacts immutable once
   selected. For each publication it checks the expected `SnapshotRevision`,
   the durable `SessionEpoch`, and the current `EffectOwner` (`SessionId`,
   `TurnRunKey`, `InvocationId`, `WorkerGeneration`). `TurnSlot` is the persisted
   turn ID, not an authority token. `RuntimeId` remains immutable per session.
2. A host transaction selects the new live and affected `TurnSlot` refs and
   records the receipt under the invocation identity. An `unchanged` save keeps
   the selected revision. A `partial` save commits a complete inventory with
   omissions and reasons; it does not fetch omissions from an older revision.
   `refused` includes policy and budget; `failed` covers staging or storage errors;
   both retain the last usable published revision. `unavailable` is explicit
   when a result cannot be recovered. Every result names the selected revision
   or explicitly says none. Distinguish save status from block status.
3. Cancellation and timeout cannot publish. Ordinary error cannot publish in
   the checked strict profile; an adapter that explicitly supports settled
   partial state may publish a verified candidate and must report `partial`.
   If a non-publishing block can leave modified globals, discard those changes
   before the next permitted
   save: isolate the invocation or replace its worker and restore the last
   selected revision. Keep a separately keyed durable receipt until its defined
   query window expires. After a stop before selection, recover the last ref and
   report an interrupted or unavailable attempt, not a successful retry. After
   selection but before reply, return the recorded result for that invocation.
4. Durability target for v1: gateway process death on a supported local store.
   Artifacts must be fully written and visible before the transaction selects
   them. Use a host store with cross-process atomic compare-and-select and
   receipts, rather than a process-local writer lock. OS and power loss are not
   promised. To add them, verify file, directory and transaction durability on
   each platform before offering that profile.

### Pin, fork, and deletion hand-off

A reader atomically selects one `SnapshotRevision` and takes a durable
`SnapshotPin`. It reads only that manifest and releases the pin after completion
or confirmed abort. GC may reclaim a revision only when no `SnapshotRef`,
`SnapshotPin`, or staged writer owns it. Use immutable blobs if hard links share
bytes. `SnapshotForkLifecycle` owns source turn selection: select the exact
retained turn ref and take the pin at DB admission with the hidden destination
reservation. A no-block turn may use an explicitly mapped preceding revision.
If prune wins before admission, report unavailable; do not substitute the live
revision or arbitrary older state. Publish fork readiness and all destination
refs in one transaction that validates the destination `SessionEpoch`. DELETE
removes access and advances that durable fence. It cannot revoke an independent
fork's existing source pin, and a stale save or copy cannot restore destination
refs or readiness. Cleanup and retries must be idempotent. Council model-input
handoff does not imply runtime state inheritance.

### Checks before adapter adoption

Use the same conformance cases for Python, Babashka, JavaScript and TypeScript:
original helper source and cold restart; correct redefinition and empty/deleted
state; partial restore and missing dependency; timeout followed by a successful
save; runtime/format mismatch and byte/digest errors; receipt loss around commit;
turn fork and fork of a fork; prune, pins, restart, and DELETE versus publication.
Add boundary fault injection to Lazytest for the Python findings, using temp paths
and promises at the actual file or checkpoint boundaries. None of the new fault
injection, native-image, adapter, or multi-gateway tests were run in this task.

### Expanded proposal model

`InitProposal` and `NextProposal` use two refs (live and one `TurnSlot`), three
revisions, one candidate, one simulated successor save, one pin, and one receipt
stopping point per run. Cases vary owner fields independently, including resumed
runs and new invocations in the same worker. They also vary expected ref,
deletion, candidate validation, outcome, and restore fault. `StopBeforePublish`
and `StopBeforeDelivery` cover the two sides of the host transaction.
`RecoverWorker` and `NextInvocation` cover the next save after timeout/cancel.
`ReplacePinned` and `CollectProposal` advance refs and collect while a reader is
pinned. The model records known-name reasons separately from the whole-checkpoint
error. A missing native source file cannot commit. Format and artifact faults
are labels, not actual codecs or hashes. The atomic host transaction and crash
ordering are assumptions to discharge in the implementation. The model does not
establish file-system durability, repeat retries, or fork-destination readiness;
the latter is a gate on `SnapshotForkLifecycle`, not implied by the pass here.

To repeat the expanded check, pass this configuration text to `check`:

```cfg
INIT InitProposal
NEXT NextProposal
CONSTANTS
  Cases = {"commit", "partial", "empty", "unchanged", "budget", "io",
           "timedOut", "cancelled", "error", "incompatible", "badSource", "badDigest",
           "noManifest", "dependency", "oldWorker", "oldRun", "oldInvocation", "oldRef",
           "deleted", "pin", "missingNative", "oversizeArtifact", "oldTurnRef"}
  Targets = {"live", "turn"}
  Atomic = TRUE
INVARIANT ProposalType
INVARIANT OwnerAndTimeoutFence
INVARIANT DeleteFence
INVARIANT RefsAreWhole
INVARIANT PinKeepsRevision
INVARIANT ReadUsesPin
INVARIANT ReceiptNamesRetained
INVARIANT ReceiptSurvives
INVARIANT RestoreIsReported
INVARIANT EmptyDoesNotFallBack
```
