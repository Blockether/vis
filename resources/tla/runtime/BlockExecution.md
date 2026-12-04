# BlockExecution

The small and adversarial configurations check the current Python block runner. The wall path waits for the execution future even when the interrupt answers false and the reply snapshot is empty. Cancel closes the hook registry. The slot update checks cancel a second time after stdout recovery.

## Code map

Paths are relative to `src/com/blockether/vis/internal/`.

| Model step | Code |
|---|---|
| `Stamp`, `SetFlag`, `Drain`, `ReadRegistration`, `Register` | `session/cancellation.clj:177–196,225–237`. The cancel lock orders reason, flag and drain. A concurrent insert either joins the batch or sees the closed registry and fires inline. |
| Cancel hook, catch and disposal | `loop/python_exec.clj:703–712,722–730`. The catch stops the block before it removes the hook. |
| Tag, reply registration, send and clear | `python/env.clj:1781–1797`; `python/worker_peer.clj:139–159`. Clearing the old tag checks the call ID. The guest reply and host future are different completions. |
| Snapshot and target selection | `python/env.clj:1771–1779,1808–1819`. The wall does not stop or wait on awaited Tasks. |
| Interrupt, watch and retire | `loop/python_exec.clj:99–191,739–746`. The wall waits before it cancels the future on a false answer. A future that throws does not count as complete in that wait. Retirement claims the worker once. |
| Completed guest error | `python/env.clj` `run-python-block` marks an error from a guest reply. `loop/python_exec.clj` `execute-code` can keep the worker and request a partial save. `SandboxPersistence` checks the final cancellation and owner gates. |
| Recover stdout and renew | `loop/python_exec.clj:762–774`; `python/env.clj:1634–1663`; `session/cancellation.clj:141–148`. The slot lock guards disposal and the cancel lock guards the final update. |

## Scope and bounds

One `SessionId` and one `TurnRunKey`. One `InvocationId` runs to a result, and a second can proceed to entry. There are at most two `WorkerGeneration` values and one owed guest reply in the first block. The model splits wall, hook and await-error stops; each can own a reply snapshot. The adversarial configuration adds two cancel sources, one wall park, one await fault and one environment disposal. The wall and control deadlines are steps, not elapsed time. The slot update creates an unbuilt replacement; a later block can build it.

`NonCancelledTimeoutSafe` covers only timeouts before a turn cancel. A competing hook can own retirement when the wall returns. The CAS marks ownership before teardown returns (`loop/python_exec.clj:109–136`). `RetirementOwnerFinishes` checks that the owner leaves its teardown step, even if another stop path returns first.

`HostProgress`, `DeadlineProgress`, and `CancelProgress` have weak fairness. The model does not require the guest to exit, the park to end, or another block to start. `WorkerLifecycle` owns actual process teardown, `HostCallRPC` owns reply routing, and `SessionTurnRuntime` owns later turn admission. The model does not cover multiple callbacks, detached Tasks, or a full second block.

## Rollback after timeout

`BlockExecution.rollback.cfg` checks the target recovery rule after the host
stops a timed-out block. It uses both guest pins and formats. The first block
can change a guest value before the timeout. The next block in the same turn
must use a new worker generation and see the saved value, not that change.
`TimeoutWithoutRollback` leaves the changed value in the context. Refusing the
checkpoint is not sufficient to prevent the next block from seeing it.

This configuration does not run guest code or prove that the engine admits
another block in the same turn. `SandboxPersistence` checks the checkpoint
publication rule separately.

## Hang evidence

`BlockExecution.evidence.cfg` checks one rule for both runtimes. The host saves
`hang.json` only for a worker that did not answer: a timeout, a failed control
request, or a cancel without a confirmed unwind. The host can keep the worker
when a Python guest error returns its reply. If there is a planned stop, such as
cancellation with a confirmed unwind, the host saves no hang report. The
host tries the capture before it stops the worker. The capture can fail, but it
does not prevent the stop. The report is JSON, the same format as the gateway
`report.json`.

| Model step | Code |
|---|---|
| `EndBlock` | Python: `loop/python_exec.clj` `retire-python-context-once!`. Babashka: `runtime/babashka.clj` `eval-block!`. A closed Babashka context is a planned stop. |
| `SaveEvidence` | `python/worker.clj` `capture-hang-evidence!` and `write-hang-report!`. |
| `StopWorker` | `python/worker.clj` `retire-worker!`; `runtime/babashka.clj` `close-context!`. |

## Results

`BlockExecution.cfg` and `BlockExecution.adversarial.cfg` pass exhaustively. An empty initial snapshot is not a reason to skip the wall wait. A hook commit after a drain of an empty vector sees a different registry state. A cancel after the early flag read cannot install a replacement slot at the final update. `BlockExecution.rollback.cfg` passes for both
runtimes (24 distinct states).

| Mutant | Failed property |
|---|---|
| `ClearAnyTag` | `NoOldClear` |
| `FutureOnly` | `NoFalseUnwind` |
| `NoRetireCAS` | `OneRetireClaim` |
| `NoWallRecheck` | `NoParkedExpiry` |
| `OverwriteReason` | `FirstReason` |
| `RenewCancelled` | `NoRenewWhenCancelled` |
| `RenewDisposed` | `NoRenewWhenDisposed` |
| `EvidenceOnDiscard` | `EvidenceOnlyWhenUnanswered` |
| `StopWithoutEvidence` | `EvidenceBeforeStop` |
| `SkipEmptyWallWatch` | `NonCancelledTimeoutSafe` |

The cases below are in `faults/`.

| Case | Failed property |
|---|---|
| `OpenRegistry` | `NoLostHook` |
| `TimeoutWithoutRollback` | `TimeoutRollsBack` |
| `EdnEvidence` | `EvidenceIsJson` |

`ClearAnyTag` enables the await fault to keep a late clear reachable without dropping the wall wait. Run `bin/check-tla --only BlockExecution` from the Vis root.
