# SandboxPersistence

## Scope and code map

One `SessionId` has a live `SnapshotRef` and one `TurnSlot` ref. Revisions 1, 2,
and 3 stand for the previous save, a candidate and a successor save. Names
stand for a helper, import, pickle and spill. Faults are labels, not actual
artifact reads or guest execution.

Paths below are relative to `src/com/blockether/vis/internal/`.

| Model action | Code |
|---|---|
| `Capture`, `StageLiveBlob` | `python/env.clj:2626-2635` rejects missing or oversized source. `session/checkpoint.clj:261-285` stages values, helper source and the manifest in one private revision. A failed stage removes the candidate. |
| `CommitRefs`, `SourceWriteError` | `session/checkpoint.clj:61-63,222-249` writes the catalog atomically. Both refs select the staged revision in that write. A failure or refusal retains the old refs. |
| Budget refusal | `session/checkpoint.clj:222-233` records a refusal with the prior revision. `loop/python_exec.clj:1008-1017` returns the receipt and a notice. |
| `ReadSource`, `RestoreAndReport` | `session/checkpoint.clj:287-293`; `python/env.clj:2802-2823,2885-2918` materializes one revision under the snapshot lock and records restore failures. If the catalog selects no revision, it can read the legacy format instead. |
| `StartIndependentRead`, `CommitRefs` | Materialize the old revision before the writer starts. The writer holds the same lock from capture through commit (`session/checkpoint.clj:213-249,287-293`). Guest replay can overlap that writer after the reader releases the lock (`python/env.clj:2891-2898`). An old pinned read is not a stale save. `NoOldName` checks the commit lineage for an ordinary restore; `NoMixedRestore` checks the pinned read. |
| Discard and replacement | `loop/python_exec.clj` `execute-code` retires the context after a timeout, cancellation, or error without a completed guest reply. |
| `GuestErrorCapture`, `PublishProposal` | `python/env.clj` `run-python-block` marks a completed guest error. `loop/python_exec.clj` `execute-code` requests a `partial` save. `session/checkpoint.clj` `publish!` checks the owner and selects verified state only while cancellation and disposal permit it. |

The legacy read uses the guest report's `:lost` entries to choose spill
files. The current read restores spill files from the manifest before it
reads that report (`python/env.clj:2893–2898`). `NeedsSpill` records the
eligible spill for each case. The model does not track the order of guest
calls within `RestoreAndReport`.

The small profile checks replacement, deletion, a committed empty state and
a legacy spill entry the guest does not request.
The adversarial profile checks budget, size, timeout, owner loss, faults and
an overlapping replay. A rejected or interrupted save can retain an earlier
state; it must not expose part of the attempted revision. The model does not
assume filesystem durability after power loss.

## Results

| Configuration | Verdict | Distinct states |
|---|---|---:|
| `SandboxPersistence.cfg` | PASS, exhaustive | 68 |
| `SandboxPersistence.adversarial.cfg` | PASS, exhaustive | 173 |
| `SandboxPersistence.manifest.cfg` | PASS, exhaustive | 684 |

| Mutant | Expected invariant failure |
|---|---|
| `LateWorkerCheckpoint` | `OwnerAndTimeoutFence` |
| `PublishCancelledError` | `OwnerAndTimeoutFence` |
| `PublishUnsettledError` | `OwnerAndTimeoutFence` |
| `NoCatalogOwnerCheck` | `NoOldOverwrite` |
| `NoSpillEligibility` | `NoOldName` |
| `NoTimeoutFence` | `NoTimedOutSave` |
| `WrongRuntimeRestore` | `RestoreMatchesRuntime` |

The cases below are in `faults/`.

| Case | Expected invariant failure |
|---|---|
| `NoBudgetNotice` | `NoSilentBudgetLoss` |
| `NoDigestCheck` | `RestoreIsReported` |
| `NoDurableReceipt` | `ReceiptSurvives` |
| `NoGCPin` | `PinKeepsRevision` |
| `NoInvocationFence` | `OwnerAndTimeoutFence` |
| `NoLiveCommitFence` | `NoMixedRestore` |
| `NoNativeSource` | `RefsAreWhole` |
| `NoReadReport` | `RestoreFailuresReported` |
| `NoRefusalReceipt` | `RefusalNamesRetainedRevision` |
| `NoRevisionFence` | `OwnerAndTimeoutFence` |
| `NoRunFence` | `OwnerAndTimeoutFence` |
| `NoTimeoutIsolation` | `OwnerAndTimeoutFence` |
| `NoTurnCommitFence` | `NoMixedRestore` |
| `NoTurnRevisionFence` | `OwnerAndTimeoutFence` |
| `ReadCurrentRef` | `ReadUsesPin` |
| `UnpinnedRestore` | `NoMixedRestore` |

`NoLiveCommitFence` and `NoTurnCommitFence` inject staged spill bytes into the
selected live or turn revision. These are fault injections, not guard
removals: the normal reader uses one revision for the manifest and artifacts
(`python/env.clj:2802-2823`). `NoCatalogOwnerCheck`
removes the catalog owner comparison. The replacement invocation has the
same worker generation and has not advanced the expected revision. `UnpinnedRestore` reads old source, lets a successor commit, and gets
spill from that successor. `NoSpillEligibility` restores a legacy spill entry the guest did not request
(`python/env.clj:2893-2898`). `NoBudgetNotice` keeps the previous revision
without reporting refusal. The separate proposal models more owner and
recovery cases than the baseline.

Run `bin/check-tla --only SandboxPersistence`.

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
   the selected revision. A `partial` save commits a complete inventory after
   a settled guest error or when it omits bindings. List each omitted binding
   and its reason. Do not fetch omissions from an older revision.
   `refused` includes policy and budget; `failed` covers staging or storage errors;
   both retain the last usable published revision. `unavailable` is explicit
   when a result cannot be recovered. Every result names the selected revision
   or explicitly says none. Distinguish save status from block status.
3. Timeout, host failure, and unconfirmed unwind cannot publish. Cancellation
   that wins the publication lock prevents publication.
   The Python adapter can keep state from a guest error after it receives the
   completed guest reply. The worker stays live, and a verified save reports
   `partial` without changing the block error. Failure to save a settled block
   leaves its live state in the worker, not in the published revision. The strict
   profile does not save guest errors. Before the next permitted save, remove
   changes from discarded invocations: isolate the invocation or replace its
   worker and restore the last selected revision. Keep a separately keyed
   durable receipt until its defined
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
`RecoverWorker` and `NextInvocation` cover the next save after a discarded
invocation. `GuestErrorCapture` accepts a completed Python guest reply only.
`RaceOwner` can replace the worker generation after capture. `CancelAfterStage`
checks cancellation between capture and the catalog write, as does
`when-live!` in `loop/python_exec.clj`. `SettledErrorIsPartial` checks that the
receipt names the new revision and reports `partial`. `PublishCancelledError`
removes only the final cancellation check. `PublishUnsettledError` accepts a
Python error without a completed guest reply. Both fail `OwnerAndTimeoutFence`.
`ReplacePinned` and `CollectProposal` advance refs and collect while a reader is
pinned. The model records known-name reasons separately from the whole-checkpoint
error. A missing native source file cannot commit. Format and artifact faults
are labels, not actual codecs or hashes. The atomic host transaction and crash
ordering are assumptions to discharge in the implementation. The model does not
establish file-system durability, repeat retries, or fork-destination readiness;
the latter is a gate on `SnapshotForkLifecycle`, not implied by the pass here.

`SandboxPersistence.manifest.cfg` runs these cases for Python (`vis-python`,
version 1) and Babashka (`vis-babashka-edn`, version 1). The artifact pin and
snapshot revision are independent. `ReadProposal` refuses a different artifact
pin even if the manifest format matches. It also checks the runtime, format
and format version before it returns any saved names. The artifact check
models session binding in `runtime/activation.clj`; the header check models
`read-manifest` in `session/checkpoint.clj`. The model does not read files or
verify guest serialization.

`WrongRuntimeRestore` changes only the runtime ID in the header and removes
only its comparison. `LateWorkerCheckpoint` changes only the active worker
generation after staging. Without that comparison, the old worker can publish
even though the turn run, invocation, epoch and expected refs still match.
Run `bin/check-tla --only SandboxPersistence`.

## Generation check

`SandboxPersistence_GenerationFence.cfg` checks the generation comparison in
`session/checkpoint.clj:213-226`. The catalog owner, epoch, session and expected
revision match. The context passed to the save supplies its own generation
(`python/env.clj:2553-2561,2626-2627`). With one owner and two possible context
generations, `NoGenerationFence` removes only the generation comparison.
The other context can then publish under the original owner. This fails
`OnlyMatchingGenerationPublishes`.
