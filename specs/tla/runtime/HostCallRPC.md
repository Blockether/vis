# HostCallRPC

Both baseline configurations pass. The host pump registers a callback's task before it submits the task to the executor. A Task cancel that takes its snapshot after submission sees the callback even if its handler has not started.

## Code map

Paths are relative to `src/com/blockether/vis/internal/`.

| Model step | Code |
|---|---|
| `PumpRegister`, `SubmitHandler`, `RejectHandler` | `python/worker_peer.clj:170–188,200–205`. Insert the task by callback ID before submission. Remove it if submission throws. A request still on the wire is not registered. |
| `TakeCancelSnapshot` and control request | `python/worker.clj:1386–1429`. A Task cancel takes the snapshot before it sends control. Its `finally` finishes only matching callbacks that were in the snapshot. |
| `ClaimCancelReplies`, `NormalClaim` | `python/worker.clj:249–270`; `python/worker_peer.clj:220–226`. Cancel removes the set, cancels its tasks, and sends replies one at a time. A normal handler sends only if it still owns the entry. |
| `Authorize`, `Effect` | `python/worker.clj:223–260`. A connection must own the caller; a trusted guest thread can name a caller only for an allowed operation. |
| Register outbound work and write | `python/worker_peer.clj:51–80,139–168`. Outbound waits are separate from callback tasks. A timeout is not proof of guest completion. |
| Pump reply and EOF | `python/worker_peer.clj:200–218`. A reply settles the outbound wait for its ID. Host EOF drains the old peer's pending waits and stops its executors. |
| Retry after false or `nil` | `python/worker.clj:1392–1393,1440–1451`. With no live worker, the loop sends no request and checks the frame every 10 ms. The host clears the frame when the call ends (`python/host.clj:129–137`). The safety checks omit these polls because they have no guest effect. This does not give a time limit for the host call. |

## Scope and bounds

The model uses one `WorkerIdentity`, up to two `TransportEpoch` values, two `SessionId` values, two `InvocationId` values and up to three `CallbackId` values. IDs can repeat across directions and epochs. Different profiles check cancel, nested work, caller checks, transport loss, retry, timeout and a serial batch of replies. The adversarial configuration uses only the Task cancel profile.

`NoMissedQueuedCallback` covers a target callback the pump already submitted before the snapshot. It does not cover a message still on the wire or a callback that starts during cleanup. The snapshot can also see a task in the hand-off to the executor. A rejected submission removes its registration. An executor task can start after cancel claims its reply but before cancel reaches that task in the batch. Only task cancellation prevents a queued handler from starting. A running handler can still produce an effect; the claim guards its reply, not the effect.

Fairness for the stock liveness checks requires an enabled write, read or settlement to progress where specified. A live guest can otherwise wait indefinitely. The model uses whole lines, not partial frames. It does not prove a wall deadline, exactly-once effects, or rollback. `WorkerLifecycle` owns replacement, `BlockExecution` owns retirement, and `ExtensionReload` owns context leases.

## Results

The late-registration fault case registers only when the handler enters. The cancel snapshot can then miss a submitted callback, and a positive result can leave that callback waiting. The stock configuration keeps the registration in the pump.

| Mutant | Failed property |
|---|---|
| `no_admission` | `DispatchUsesAuthority` |
| `no_claim` | `OneReplyWinner` |
| `no_direction` | `ReplyUsesDirection` |
| `no_epoch` | `NoStaleSettlement` |
| `no_invocation` | `CancelOnlyTarget` |
| `no_snapshot` | `NoCleanupClaim` |
| `no_thread_door` | `ThreadDoorUsesAllowlist` |

The cases below are in `faults/`.

| Case | Failed property |
|---|---|
| `inline_pump` | `NestedSettles` |
| `late_registration` | `NoMissedQueuedCallback` |

The mutants and fault cases import the baseline. Each mutant disables one guard. Run `bin/check-tla --only HostCallRPC` from the Vis root.
