# HostTaskSettlement

The persisted gateway reserves a durable Task intent before it publishes a start. Startup checks the intents of dead owners. A start that reached the journal can recover a cancelled end even if the Task did not receive a start receipt. A staged end keeps its own outcome.

## Code map

Paths are relative to `src/com/blockether/vis/internal/`.

| Model step | Code |
|---|---|
| `Start` | `gateway/wiring.clj:58–64,116–119`; `task.clj:222–243`; `persistance/sqlite/core.clj:9008–9023`. The reservation allocates a durable number and stores a start intent before the row can publish. An unlisted Task (`listed? false`, a `council.changed` watch) has no client row, no number reservation and no intent. It ends with its turn: see `CouncilRequestWatch`. |
| `PublishStart`, `ReceiveStart`, `PublishEnd` | `task.clj:90–101`; `gateway/state.clj:9592–9596`; `persistance/sqlite/core.clj:9032–9038`. A journal write and its receipt are separate steps. Pending receipt work belongs to the local outbox and is lost on process death (`task.clj:8–13,28–34,95–101`). The model clears both pending receipt flags at crash; journal rows and recorded receipts remain. A successful end receipt deletes the intent. |
| `StoreEndIntent`, `CommitEnd`, `Sweep` | `task.clj:162–196,597–629`; `persistance/sqlite/core.clj:9025–9030`. Normal settlement stages the end before it releases the waiters and queues the end. Worker sweep stages its own cancelled ends. |
| `StartGateway`, `PlanRepair` | `gateway/server.clj:2530–2542`; `gateway/state.clj:7342–7349,7369–7390,7412–7414`. Startup filters by dead process owner. A start receipt or a matching journal start permits repair when there is no staged end. |
| `ReplayEnd`, `Ack` | `gateway/state.clj:7353–7367,7372–7382`. If the journal already has the matching end, recover that event and close the intent. Do not append again. |
| `RepairActivity` | `gateway/state.clj:7392–7396,7415–7417`. Settle a running Activity owned by a dead process. |
| `OpenBlock`, `StartShell`, `LateTask` | `python/env.clj` (`run-python-block`), `python/host.clj` (`own-tasks!`, `dispatch`), `task.clj` (`running-shell-ids`, `register!`). A block records the IDs of live shell Tasks before it calls Python. Each context has its own admission flag. Its callbacks cannot register new Tasks after retirement. |
| `RetireShells`, `ReplaceShellWorker` | `loop/python_exec.clj` (`retire-python-context-once!`), `python/env.clj` (`retire-python-context!`, `renew-python-sandbox!`), `python/worker.clj` (`publish-worker!`), `task.clj` (`sweep!`). The sweep keeps live shell Tasks from before the block and releases the old context's waits. It does not sweep work from the new context. |
| `AttachShell`, `StopShell`, `DisposeShells` | `foundation/shell.clj` (`shell-attach`, `stop-bg-generation!`), `python/env.clj` (`dispose-sandbox!`), `gateway/state.clj` (`teardown-session-async!`). A new handle uses the same shell generation. A stop still stops that generation. Session teardown stops all Tasks. |

## Scope and bounds

A Task belongs to one `SessionId`. A block that waits for it owns only that wait, not the Task. The small configuration uses one worker generation and one waiter without a gateway crash. The adversarial configuration uses one generation, two waiters and a crash. It checks recovery safety and eventual recovery when the repair steps can progress. The replacement configuration uses two worker generations, manual Tasks and no waiters to check safety against a late sweep of the old generation. The competing configuration uses the recovery scan and a Task with a distinct persisted number in the same session. It models live work from another persisted process during the scan, not admission on a gateway before startup completes.

The model treats SQLite and the journal as intact. It can lose a receipt, not a stored row. A crash can land after the end intent and before the local row update. No extra process runs recovery at the same time. Recovery errors in `gateway/state.clj:7412–7417`, a deleted session, and a second crash during startup are out of scope. `GatewayJournal` owns durability once a publication reaches it. `WorkerLifecycle` owns the death notice. `HostCallRPC` owns transport cancellation. The model does not require the tool or its cancel callback to finish.

The shell configuration runs a separate slice. It checks a single session with one earlier shell, one shell started during a failed block, and a shell in another session. It models retirement, a new worker, a new wait on the same shell generation, and full disposal. It does not model shell aliases that are used again after exit; see `ShellPtyHandles` for that check. `BlockExecution` and `SandboxPersistence` own the decision to retire or keep a worker.

## Results

All five baseline configurations pass exhaustively. Without the start intent, the repair scan has no row for a journaled start. Without the journal fallback, the scan misses a start whose receipt was not stored. Both faults fail `InterruptedStartRepaired`.

| Mutant | Failed property |
|---|---|
| `CurrentOwner` | `OldSweepCannotStopNew` |
| `DeadOwner` | `DeadOwnerOnly` |
| `DedupEnd` | `OnePublishedEnd` |
| `InterruptStart` | `InterruptedStartRepaired` |
| `LoseBeforeReceipt` | `EndReceiptFollowsPublication` |
| `ManualWait` | `ManualInterruptBeforeCommit` |
| `OneEnd` | `OneEnd` |
| `OneRelease` | `OneRelease` |
| `SessionScope` | `SessionScoped` |
| `StableKey` | `StableRepairIdentity` |
| `SweepPriorShell` | `PlannedRetireKeepsPriorShell` |
| `KeepFailedShell` | `FailedInvocationShellStopped` |
| `DisposeKeepsShell` | `DisposeStopsShells` |
| `KeepOldWait` | `OldWorkerWaitsReleased` |
| `LateTask` | `NoLateTask` |

The cases below are in `faults/`.

| Case | Failed property |
|---|---|
| `KeepEndIntent` | `RecoveredTerminal` |
| `KeepAcknowledgedEnd` | `EndReceiptClearsIntent` |
| `RepairActivity` | `RecoveredActivity` |
| `RepairOpenBlock` | `AllDeadActivityClosed` |
| `SkipStartIntent` | `InterruptedStartRepaired` |
| `DetachOnly` | `DetachKeepsTask` |

`KeepEndIntent` skips the normal staging write. `LoseBeforeReceipt` lets deletion occur before the journal publishes the end. Neither changes `Crash`. `StableKey` drops the key check on the journal start lookup, so the repair can treat a different Task’s start as its own. The append target and payload still come from the original intent (`gateway/state.clj:7373–7388`). The persisted baseline allocates numbers in SQLite and does not reuse them after a process restart (`persistance/sqlite/core.clj:9008–9023`). The journal match uses the Task ID, start time and event type within the session (`gateway/journal.clj:1376–1390`).

`faults/HostTaskSettlement_StaleReceipt.cfg` injects a fault: it retains a pending start callback from the dead process. It fails `NoStalePublisherReceipt`. This is not a guard mutation or a baseline defect.

Run `bin/check-tla --only HostTaskSettlement` from the Vis root.
