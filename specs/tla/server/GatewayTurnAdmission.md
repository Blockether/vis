# Gateway turn admission

## Current code

Paths start at `src/com/blockether/vis/internal/gateway/`.

| Action | Source | Rule |
|---|---|---|
| `Submit` | `server/turns.clj:199-220`; `state.clj:546-564,3836-3868,3913-3936,3963-3998` | The registry swap admits a normal turn to the current slot, queues it, or returns the record for a duplicate key. |
| `Cancel`, `Sweep` | `state.clj:3682-3709,5045-5071,5117-5138` | An ID-less cancel checks the current turn's key, marks it, and removes queued rows with timestamps strictly below the cancel stamp. |
| `Finish` | `state.clj:3619-3638,3723-3760` | A failed turn can hold distinct queued requests. The cancel terminal sweeps the queue again. |
| `StartQueued`, `ExplicitResume`, `ConsumeResumeKick` | `state.clj:2549-2556,3527-3536,3566-3585,3640-3654,3734-3741` | Start no queued turn while the slot is held or the queue is paused. The cancel floor filters automatic selection. An explicit resume clears the floor even if the queue was not paused. It requests an immediate forced drain only if it clears a pause. The prior cancel stamp remains available to the terminal sweep. |

## Bounds and results

One `SessionId`, three ordinary HTTP submissions, two distinct idempotency keys. Only the registry's normal current-turn slot is modeled. It is not a bound on parallel work from other routes, processes, agents, or explicit in-turn delivery. A cancel accepted for this slot is assumed to reach its terminal; worker and cancellation-hook races are out of scope. A terminal and the second cancel sweep form one action. No marked queue priority, persistence failure, or gateway restart is modeled. At this bound at most one distinct request queues at a time.

`GatewayTurnAdmission.cfg` passes for 294 states. It checks `TypeOK`, `OneRunning`, `IdempotentKey`, `OwnerCancel`, and `NoAutoStartHeld`.

`GatewayTurnAdmission.adversarial.cfg` fails `NoAutoStartHeld`. Queue a turn, then mark the active turn as cancelled in the same millisecond. Both sweeps use `<` to remove rows and both miss the queued turn. The automatic picker uses `<` again and permits it to start (`state.clj:2549-2556,3527-3536,3686-3691,3734-3746,5049-5061`). The trace needs equal timestamps, not a race in the registry swap.

| Mutant | Failed property | Trace |
|---|---|---|
| `IgnoreCurrent` | `OneRunning` | A distinct submit starts in an occupied slot. |
| `IgnoreKey` | `IdempotentKey` | A repeated submit adds a second record for the same key. |
| `IgnoreCancelOwner` | `OwnerCancel` | A caller cancels without the current turn's key. |
| `IgnorePause` | `NoAutoStartHeld` | A queue kick starts held work before resume. |

Run `bin/check-tla --only GatewayTurnAdmission` from the Vis root.
