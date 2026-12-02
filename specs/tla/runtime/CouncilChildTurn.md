# CouncilChildTurn

The ordinary and adversarial configurations pass. A raw wake holds `agent-lock` from the leader check through turn admission or refusal. `cancel-turn!` takes the same lock to set the stop mark, then runs the interrupt outside the lock. The exhaustion update tests the sampled attempt and current budget before it writes.

## Code map

Paths are relative to `src/com/blockether/vis/internal/`.

| Model step | Code |
|---|---|
| `ReadLeader`, `FollowUp`, `RefuseWake` | `gateway/state.clj:7195–7214,7195–7214,7233–7263,9460–9469`; `session/agents.clj:84–93,2116–2134`. The queue check rejects a stopped leader for a cancelled child. |
| `StopLeader` | `gateway/state.clj:8145–8153`. The stop mark takes the wake lock. |
| `ObserveExhaustion`, `CommitExhaustion` | `session/agents.clj:532–549`; `persistance/sqlite/core.clj:6552–6572`. SQL compares the current count to the limit and compares the sample's status, resume fields, start time and iteration count. The model uses an attempt label instead of those row fields. |
| `Cancel` | `gateway/state.clj:8995–9023`. Cancel writes the child status before it interrupts the child. |
| Explicit `FollowUp` and grant | `gateway/state.clj:9083–9089,9512–9538`. Explicit admission is one bounded successful action here. |
| Child terminal row and Task | `gateway/state.clj:4573–4586`. It archives the child turn and settles its attempt Task. |

The backstop can archive the turn before the old worker returns
(`gateway/state.clj:5262–5304,6457–6474`). The question wait sees the cancel
and removes its entry in `finally` (`session/agents.clj:1809–1821`).
`CancelBackstop` closes the question when it archives the turn, so it does
not show an archived turn with its old question still open.

## Scope and properties

One leader, one managed child, one spawn key, two attempts, two wakes, a budget cap of two and one open question per attempt. The ordinary configuration uses one leader run. The adversarial configuration uses two. No fairness is assumed. The child can keep its durable budget across turns. `SessionTurnRuntime` owns ordinary admission and terminal settlement. `SandboxGrantEpoch` owns the live policy; the model checks which explicit attempt has a grant, not the content of that grant. Queue rollback, dependency order, other stop paths, and provider deadlines are out of scope.

`NoRestartAfterLeaderStops` still checks the stop mark. The model no longer treats a leader waiting for a person as a stop mark. A split read stores the observed `TurnRunKey` while it holds the lock. A second wake cannot use that observation. The exhaustion write can overlap cancel, but it does not apply its old update to a cancelled row or a different attempt. Commit does not recheck the turn, question or handoff state. `AttemptFence` is not mutation-tested in isolation: the remaining count and status checks block the old trace within these bounds. The exhaustion and status mutations each remove only one SQL predicate.

## Results

| Mutant | Failed property |
|---|---|
| `BudgetFence` | `OnlyExhaustedWrites` |
| `BudgetStatus` | `CancelledStaysCancelled` |
| `GrantBound` | `GrantBelongsToAttempt` |
| `HandoffRenewal` | `RenewOnlyWithoutIncrease` |
| `LeaderLive` | `NoRestartAfterLeaderStops` |
| `OneSpawn` | `OneSpawn` |
| `ReplyCancel` | `NoReplyAfterCancel` |

`LeaderLive` removes the stop-mark lock check. The **PROPOSAL** case `faults/CouncilChildTurn_LeaderIdentity.cfg` turns off the stop-mark lock and leaves only the liveness check. It fails `LeaderRunOwnsWake`: the check does not tell a successor from the leader that allowed the wake. Set `LeaderRunFence = TRUE` to test the proposed equality check. The baseline uses the lock, not that equality check.

Run `bin/check-tla --only CouncilChildTurn` from the Vis root.

## Removed cases

`AttemptIdentity` did not isolate the attempt check within the current bounds. The budget and grant checks remain separate.
