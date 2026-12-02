# CouncilRequestWatch

The baseline passes. A `council.changed` watch is a Task of the leader turn that made it. It is never a client Task row. The end of that turn cancels it, also when the person stops the turn. A watch that waits has an active child: when no child is active, the watch ends with an empty batch.

## Code map

Paths are relative to `src/com/blockether/vis/internal/`.

| Model step | Code |
|---|---|
| `Register`, `Recheck` | `session/agents.clj:1108–1143`. An open request settles the watch at once. Else the watch waits, and the idle check runs after the registration (`:1141`). |
| `Register` row | `session/agents.clj:1122`; `task.clj:60–77,82–85,232–235`. `:listed? false` keeps the watch out of each client row, Task snapshot and durable intent. |
| `Ask` | `session/agents.clj:1145–1155,1794–1801`. A committed request settles each pending watch with a batch. |
| `ChildEnd`, `SettleIdle` | `gateway/state.clj:4573–4585`; `session/agents.clj:1099–1106`. The child row ends first, then the check reads the children of the leader. |
| `TurnEnd` | `gateway/state.clj:4557–4563`; `session/agents.clj:1083–1097`. Each end of a turn, also a stop, runs `finish-turn!`. |

## Scope and properties

One leader, one leader turn, two children and two watches. A child is `queued`, `running` or `waiting` in the store; the model joins these as `active`. A watch made by the HTTP route `POST …/council/changed` has no turn and is out of scope. `HostTaskSettlement` owns the Task row and its end. `CouncilChildTurn` owns the child turn.

| Property | Meaning |
|---|---|
| `NoWatchAfterTurn` | After the turn ends, by an answer or by a stop, no watch waits. |
| `NeverListed` | A client Task list never shows a watch. |
| `NoEmptyBatchWithRequest` | An empty batch never hides an open request. |
| `WaitsOnlyForActiveChild` | A watch that waits forever has an active child forever after. Fairness applies to the idle check and the registration check only. |

`NoEmptyBatchWithRequest` has no mutant: a child end also closes its request, so no step can break it within these bounds.

## Results

| Mutant | Failed property |
|---|---|
| `Listed` | `NeverListed` |
| `NoChildSweep` | `WaitsOnlyForActiveChild` |
| `NoRecheck` | `WaitsOnlyForActiveChild` |
| `NoTurnEnd` | `NoWatchAfterTurn` |

`NoChildSweep` removes the idle check after a child end. `NoRecheck` removes the check after the registration: a child that ends before the watch exists leaves the watch with no end.

Run `bin/check-tla --only CouncilRequestWatch` from the Vis root.
