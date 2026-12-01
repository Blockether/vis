# BlockExecution

**Baseline fails on three properties.** The model follows the current Python block runner. It does not change the runner.

## Scope and bounds

- One `SessionId` and one `TurnRunKey`. One full `InvocationId`, then one new invocation through guest entry.
- At most two `WorkerGeneration` values: the first worker and a replacement after renewal. The next invocation can keep the first worker or fail a context or worker check.
- One guest reply in the first block, one host future, and three stop paths: wall, cancel hook, and await error. All can take a reply snapshot. The wall timeout and the await-error catch are alternatives. Reply registration, write queue, send, guest entry and exit, receipt of the reply, and host future completion are separate steps.
- The small configuration does not start a turn cancel, a park, an external await interruption, or a disposal. The adversarial configuration permits one user cancel, one watchdog cancel, one park with release, one external await interruption, and one disposal during renewal or next admission. Both track the next invocation. The cancel registry starts empty for this slice.
- A wall expiry, a 1 s interrupt deadline, a 2 s unwind deadline, and a bounded stdout read are abstract steps, not elapsed time in the model. The wall need not expire while it is parked. Renewal makes an unbuilt slot; the next entry can build it.
- `HostProgress`, `DeadlineProgress`, and `CancelProgress` have weak fairness. The grouped steps have finite paths within the bound. There is no fairness for a guest reply, natural guest exit, park release, or later submission. `StopSettles` assumes teardown returns and the host can run the relevant steps.

## Code map

Paths in the table are relative to `src/com/blockether/vis/internal/`, except `Worker.java`, which is in the pinned `vis-python-runtime`.

| Model steps | Code |
| --- | --- |
| Stamp, set flag, drain, read the flag during registration, insert or fire, dispose | `session/cancellation.clj:129,171–191,219–225`; `loop/python_exec.clj:686–713` |
| Start the future, tag the invocation, register the pending reply, queue and send the write, enter and exit, settle reply and future | `loop/python_exec.clj:607–684`; `python/env.clj:124–128,1769–1785,2329–2332`; `python/worker.clj:1198–1221,1235–1243`; `python/worker_peer.clj:50–79,132–153,164–208`; `Worker.java:206–230,298–329` |
| Park or release; read and recheck the sampled deadline | `config/runtime_settings.clj:318–326,364–385`; `loop/python_exec.clj:572–579,705–713` |
| Read retirement, snapshot replies, read the target, handle true/false/failure/deadline | `loop/python_exec.clj:90–98,154–179,725–732`; `python/env.clj:1759–1767,1797–1807`; `python/worker.clj:1194–1196,1260–1269,1279–1320`; `Worker.java:181–189,225–230` |
| Catch an await error before hook disposal; only the wall joins its watcher; both false paths cancel the waiter | `loop/python_exec.clj:172–179,705–713,721–729` |
| Wait for replies; claim teardown once; complete teardown or return from a losing claim | `loop/python_exec.clj:100–152`; `python/env.clj:1743–1755` |
| Recover stdout, check renewal, publish, and admit the next block | `loop/python_exec.clj:181–198,731–809`; `python/env.clj:820–858,1592–1651,1769–1785,2310–2332`; `loop/python_exec.clj:855–902`; `python/worker.clj:1143–1167,1198–1221` |

## Review changes

- The first reply can be pending before the request reaches the wire. The host can queue the write before cancellation, and a queued write can finish after cancellation. The host can also reach the non-interruptible registration and write submission steps after cancellation if its body had already begun.
- `ThrowAwait` enters a separate stop when the future throws cancellation, or when the await thread is interrupted. That stop runs before hook disposal and does not join its watcher. `JoinWall` is a distinct step; a wall with a watcher cannot take the false branch's future cancel before joining it. Direct control failure still cancels when retirement returns and can proceed to a watcher if the snapshot was not empty.
- `CommitRenewal` records whether stdout recovery has already run. The next invocation has separate submission, context, tag, send, and guest-entry steps. Its context or worker can close before entry. The old invocation can clear its host tag late; the model checks that it cannot clear the new tag. A new mutant removes the tag comparison.
- `FreshNext` documents identity and ordering in this bounded slice. It does not claim that a second invocation completes or that RPC routing already has an independent proof.

## Findings

### `TimeoutSafe`: a wall can leave a request eligible to run while the turn is not cancelled

1. The wall expires and the loop removes the block's cancel hook. The wall takes an empty reply snapshot and reads no block ID. Interrupt returns false.
2. The already-running future records its block ID. The false result and the empty snapshot skip the watcher and retirement. The loop cancels only the future, recovers stdout, and publishes a timeout with the worker kept.
3. The shortest model trace then registers the reply and queues the write. The work began before cancellation; setting the future state does not stop that thread. An alternate schedule sends the request before future cancellation and leaves it waiting in the guest executor.

`python/env.clj:1759–1785,1797–1807` has no lock that joins the two reads to submission. The false branch at `loop/python_exec.clj:172–179` does not take a new snapshot. `python/worker_peer.clj:132–153` keeps the sent request valid after caller cancellation. `Worker.java:316–329` dispatches it independently. The alternate schedule does not need a socket write after future cancellation. A JVM probe used the actual host interrupt and stdout functions with a fake peer: the snapshot was empty, the request was sent, the future was cancelled, no retirement ran, and the fake guest entered after the stop returned. No native run was made.

### `NoLostHook`: a drain of an empty vector can miss a concurrent insert

1. `on-cancel!` reads the empty callback vector and reads the flag as false inside `swap!`.
2. A cancel stamps its reason, sets the flag, then drains the empty vector. `(empty [])` returns the same object on this version of Clojure.
3. Registration still commits with its old vector reference and does not call the hook. The only cancel has already drained.

A latch forced this order in the actual namespace with Clojure 1.12.6. The flag was true and the first reason stayed set, but the live callback count was 1 and its fire count was 0. See `session/cancellation.clj:182–191,222–225`. This trace needs an empty registry at the first read. The usual gateway launcher adds another hook, but starts the worker before it registers that hook (`gateway/state.clj:6497–6538,6547–6572`). The finding does not say all gateway cancels lose their hook, or that no other path can stop the block.

### `NoRenewWhenCancelled`: the flag read does not fence renewal

1. The wall claims and finishes retirement, recovers stdout, and reads the turn flag as false.
2. A cancel sets the flag before the loop calls `renew-python-sandbox!`.
3. The slot lock checks retirement and disposal, but not the turn token. It installs an unbuilt replacement.

See `loop/python_exec.clj:725–757`, `session/cancellation.clj:222–225`, and `python/env.clj:1644–1651`. This is a contract gap, not evidence that a worker starts, that code replays, or that the cancelled turn submits another block. The dispose guard still holds.

## Checks

`PASSED` means the checker completed the search for that row. Failure counts are counts at the first counterexample. Times are checker times from one local run.

| Configuration | Verdict | Distinct / generated | Depth | Time (ms) |
| --- | --- | ---: | ---: | ---: |
| `BlockExecution.cfg` | FAIL: `TimeoutSafe`, 18 steps | 375 / 660 | 19 | 6.164 |
| `BlockExecution.adversarial.cfg` | FAIL: `NoLostHook`, 5 steps | 149 / 275 | 6 | 6.161 |
| Adversarial, `TypeOK` and `NoRenewWhenCancelled` only | FAIL: `NoRenewWhenCancelled`, 20 steps | 187,171 / 576,695 | 21 | 284.044 |
| Small, omit `TimeoutSafe` | PASS: remaining safety and liveness | 1,146 / 2,261 | 35 | 19.881 |
| Adversarial, omit the three known failures | PASS: remaining safety and liveness | 5,114,377 / 20,289,556 | 45 | 69,133.091 |
| `FutureOnly` | FAIL: `NoFalseUnwind`, 11 steps | 3,164 / 7,863 | 12 | 16.958 |
| `NoRetireCAS` | FAIL: `OneRetireClaim`, 16 steps | 21,653 / 58,947 | 17 | 44.285 |
| `NoWallRecheck` | FAIL: `NoParkedExpiry`, 10 steps | 1,629 / 3,867 | 11 | 13.986 |
| `RenewDisposed` | FAIL: `NoRenewWhenDisposed`, 19 steps | 54,590 / 153,853 | 20 | 90.969 |
| `OverwriteReason` | FAIL: `FirstReason`, 2 steps | 14 / 17 | 3 | 6.205 |
| `ClearAnyTag` | FAIL: `NoOldClear`, 23 steps | 716 / 1,352 | 24 | 8.887 |

Each mutant has its own cfg. The mutant drops one check. `FutureOnly` accepts a cancelled future while its snapshotted reply is still owed. `NoRetireCAS` lets two stop paths both claim teardown. `NoWallRecheck` times out after a park moved the sampled deadline. `RenewDisposed` reopens a disposed slot. `OverwriteReason` lets the second cancel replace the first reason. `ClearAnyTag` lets cleanup of the first call delete the second call's tag. This mutant runs with the small settings and follows the second invocation. The other mutants allow cancellation, park, and disposal but do not inject an external await fault or follow the second invocation. None fails by deadlock, parse error, or incomplete search.

Run `vis_everystate.check(path, config=...)` from the checker project. Use the same-name cfg by default. For the isolated renewal check, keep `SPECIFICATION Spec` and the adversarial constants, and use only `INVARIANTS TypeOK NoRenewWhenCancelled`. For each remaining-properties run, remove only the named failed invariants from the stated cfg and keep its temporal properties.

## Open assumptions and limits

- `WorkerLifecycle` owns fencing of a retired worker key and physical process teardown. This model separates the marker from return of teardown; the liveness checks do not prove an OS-level kill deadline.
- `HostCallRPC` owns correlation, reply delivery, and peer loss. A reply still owed survives cancellation of its host future. The old reply updates only the first invocation's slot by construction here. The model does not prove routing, transport epochs, or exactly-once host effects.
- `SessionTurnRuntime` owns later admission and terminal publication outside the block. The model assumes no later submission after the turn sees its cancel flag. It gives the later invocation a new ID and follows it only to entry.
- `SandboxGrantEpoch` owns grant replacement. This slice does not change grants.
- The model omits multiple unrelated callbacks, detached or awaited Tasks, parse failures before the call ID is set, and nested wall holds. The second invocation does not run its own wall or watcher. The stop target tracks the first invocation only; timing and routing of control replies across invocations belong to `HostCallRPC`. It uses one outstanding reply as the representative tracked snapshot and does not prove that the snapshot is complete. It tracks stdout recovery order, but not bytes, activity rows, or view effects. JVM probes did not run the full gateway or native worker.

## PROPOSAL (not in the baseline)

- Fence submission against stop, or wait for the real reply or worker retirement before a timeout returns. Do not treat cancellation of a host future as completion of a guest request.
- Change hook registration and drain so a read of an open registry cannot commit after cancellation without a callback claim.
- If the contract forbids renewal after cancellation, give slot renewal and cancellation one atomic decision. Do not treat an unbuilt slot as a started process.
