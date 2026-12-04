# Gateway turn admission

## Current code

Paths start at `src/com/blockether/vis/internal/gateway/`.

| Action | Source | Rule |
|---|---|---|
| `Submit` | `server/turns.clj:199-222`; `state.clj:546-564,6941-6974,7023-7042,7083-7104` | The registry swap admits a normal turn to the current slot, queues it, or returns the record for a duplicate key. Queued rows receive the current queue epoch. |
| `Cancel`, `Sweep` | `server/turns.clj:376-406`; `state.clj:6772-6826,8144-8189,8217-8256` | An ID-less cancel checks the current turn's key. One registry swap marks the turn cancelled and advances the queue epoch. The sweep removes queued rows from earlier epochs. |
| `Finish` | `state.clj:6467-6480,6828-6861` | A failed turn can hold distinct queued requests. The cancel terminal sweeps again with its own floor. |
| `StartQueued`, `ExplicitResume`, `ConsumeResumeKick` | `state.clj:5655-5662,6625-6646,6664-6710,6750-6764` | Start no queued turn while the slot is held or the queue is paused. The cancel floor filters automatic selection. An explicit resume clears the session floor even when the queue is not paused. It requests an immediate forced drain only if it clears a pause. The prior floor remains available to the terminal sweep. |

## Bounds and results

One `SessionId`, three ordinary HTTP submissions, two distinct idempotency keys. Only the registry's normal current-turn slot is modeled. It is not a bound on parallel work from other routes, processes, agents, or explicit in-turn delivery. A cancel accepted for this slot is assumed to reach its terminal; worker and cancellation-hook races are out of scope. A terminal and the second cancel sweep form one action. No marked queue priority, persistence failure, or gateway restart is modeled. At this bound at most one distinct request queues at a time. The model uses a set of earlier rows instead of numeric epochs.

`GatewayTurnAdmission.cfg` and `GatewayTurnAdmission.adversarial.cfg` each pass for 266 distinct states. They check `TypeOK`, `OneRunning`, `IdempotentKey`, `OwnerCancel`, and `NoAutoStartHeld`. Queue order does not depend on clock ticks, so the two checks reach the same states.

`faults/GatewayTurnAdmission_WallClockOrder.cfg` fails `NoAutoStartHeld`: queue a turn, then mark the active turn as cancelled in the same millisecond. With the old strict timestamp comparison, the sweeps miss that queued turn and the picker allows it to start.

| Mutant | Failed property | Trace |
|---|---|---|
| `IgnoreCurrent` | `OneRunning` | A distinct submit starts in an occupied slot. |
| `IgnoreKey` | `IdempotentKey` | A repeated submit adds a second record for the same key. |
| `IgnoreCancelOwner` | `OwnerCancel` | A caller cancels without the current turn's key. |
| `IgnorePause` | `NoAutoStartHeld` | A queue kick starts held work before resume. |

Run `bin/check-tla --only GatewayTurnAdmission` from the Vis root.
