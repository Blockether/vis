# CouncilChildTurn

## Scope

One leader, one managed child, one spawn key, two attempts, two follow-up entries, and at most one
open question per attempt. The budget starts at one and can increase to two. The durable count
carries across attempts. A provider failure is the terminal turn result after routing ends. The
leader can retry with a new attempt in the same child session. A same-key retry returns the prior
spawn, not a second child. No fairness is assumed: a leader can stop or wait for a person and a
provider can stay pending. The model checks safety, not a deadline or service guarantee.

Code paths below are relative to `src/com/blockether/vis/internal/`, at `4ef6bee6a`.

| Edge | Code |
|---|---|
| Spawn, retry key, ordinary turn slot | `gateway/state.clj:9100–9266,7192–7229` |
| Iteration claim, extra handoff, optional renewal | `session/agents.clj:506–544,1815–1820`; `persistance/sqlite/core.clj:6581–6624` |
| Question, reply, timeout, and budget increase | `session/agents.clj:1709–1823,1899–1919` |
| Store cancel, then interrupt the turn | `gateway/state.clj:8837–8870` |
| End child row and Task before a new attempt | `gateway/state.clj:4520–4548`; `session/agents.clj:630–658,1456–1484` |
| Classify failed provider turn | `session/agents.clj:752–793` |
| Save entry, refuse wake or bind a turn | `council/core.clj:221–245`; `gateway/state.clj:7158–7238` |
| Reserve follow-up, write new grant, send the wake | `gateway/state.clj:8930–8936,9359–9385` |

## Findings in the current code

### C1. A budget write can replace a child cancel

1. Spawn the child. Start its turn. Claim the last paid iteration. Take the handoff iteration.
2. The next claim fails. The loop reads an exhausted child with status `running` and an already
   used handoff (`session/agents.clj:529–541`). Pause after that read.
3. The leader cancels. `cancel-child!` writes `cancelled` before it interrupts the child
   (`gateway/state.clj:8857–8864`).
4. The child continues the old branch and writes `budget_limited` (`session/agents.clj:541–542`).
   The SQL update tests only the session ID (`persistance/sqlite/core.clj:6553–6567`). The terminal
   path keeps `budget_limited` when it runs after that write (`session/agents.clj:643–652`).

The `CancelledStaysCancelled` trace reaches step 4. A cancel receipt does not protect the child row
from this stale write. The claim transaction already prevents a paid claim after cancel; the
unconditional write is a different path.

### C2. A leader stop can land between a follow-up check and admission

1. Cancel a child that still has budget. A running leader sends it a new, non-reply ping. The
   Council entry is saved; dispatch reaches the child follow-up in `gateway/state.clj:7192–7223`.
2. `prepare-council-wake!` calls `queue-turn!`; its `resumable?` reads a live leader
   (`gateway/state.clj:7158–7174,9307–9316`; `session/agents.clj:84–93,2069–2073`).
3. Before the resume write, stop the leader with `cancel-turn!`. It sets `cancelling_at` and fires
   the token without `agent-lock` (`gateway/state.clj:7993–8023`).
4. The resume transaction checks the child ID, status and budget, not the leader run or its stop
   mark. It can write `queued` after that mark (`persistance/sqlite/core.clj:6727–6747`).

The `NoRestartAfterLeaderStops` trace ends at the queued child row, before any provider request.
The earlier eligibility checks on the ping do not close this window.

## Proposed guards and review traces

**PROPOSAL:** Check attempt ownership, status and remaining budget at the budget write. Serialize
leader stop and admission or use one admission fence that covers the leader's current `TurnRunKey`
and stop mark. The proposal checks both identities at the commit step. It does not choose how to
share the fence across the database and registry.

- `AttemptIdentity`: The first attempt reads exhaustion. Extend its budget, cancel it and let the
  cancel backstop archive it without waiting for the old worker. A follow-up spends the added
  budget and reaches its own exhaustion. With only the status and budget check, the old write
  now succeeds against the successor. The attempt equality rejects it.
- `LeaderIdentity`: Read leader run 1 for a raw wake of a cancelled child. Stop run 1 and start
  run 2. A liveness-only guard allows the old wake to commit. The run-key equality rejects it.
- `ReplyCancel`: Save a reply and request cancellation of the attempt Task, without yet changing
  the child row. A row-only read returns the reply. The actual wait also reads the Task cancel
  state (`session/agents.clj:1002–1009,1756–1768`; `task.clj:364–391`).
- `HandoffRenewal`: In the handoff, ask for a budget increase. Extend the budget while the child
  waits. End the wait. The before/after comparison prevents renewing the extra handoff in this
  case (`session/agents.clj:1799–1820`).

The backstop is not a new production operation. It represents the terminal owner that can archive
while the old worker is still blocked (`gateway/state.clj:5228–5265`, baseline). The safety
properties record which identity actually authorized an effect; they do not depend on the old
attempt still having a row or on the old leader still being stopped.

## Assumptions

- `SessionTurnRuntime` owns the ordinary turn slot and terminal fence. Here it can retire a
  cancelled worker and start a replacement without waiting for that worker's pending write.
  The proposed order of a leader's stop and a child admission needs an integration check.
- `SandboxGrantEpoch` owns the live jail policy and its application before the next block.
  An explicit follow-up needs `BindGrant` before start. A raw wake has no fresh-grant guarantee.
  The split leader check models the raw wake. The explicit `council.run` admission is a single
  successful hand-off here; the model does not check all intermediate rollback or dependency steps.
- Reply arbitration models the cancel state read in the wait loop, not atomic read plus delivery.
  The before/after comparison captures the observed budget values. The model does not run another
  old question callback after the backstop. Budget increase and reply publication are separate.
- The ordinary config has one leader run. The adversarial and proposal configs have two. All use
  one child, one spawn key, two attempts, two wakes, a budget cap of two and no fairness. Dependency
  order, pause and provider choice, grant content, cross-process locks, forms, and orphan Council
  outcomes are out of scope.

## Checks

`CouncilChildTurn.cfg` uses the ordinary model with no interleaving inside the two split checks.
`CouncilChildTurn.adversarial.cfg` uses the split checks with both status and both identity fences
off. To check C1 alone, remove `NoRestartAfterLeaderStops` from the adversarial list. For the
proposal, set `FenceBudgetWrite`, `FenceLeaderRead`, `AttemptFence`, and `LeaderRunFence` to
`TRUE` in a copy of the adversarial config. All runs used `vis_everystate.check`. Depth includes
the initial state. The time is the checker time rounded up. Failure counts are search prefixes.

| Check | Verdict | Distinct | Generated | Depth | Time |
|---|---|---:|---:|---:|---:|
| Council ordinary | PASS | 189,621 | 1,165,497 | 26 | 672 ms |
| Council adversarial | FAIL: `NoRestartAfterLeaderStops` | 671 | 1,801 | 7 | 12 ms |
| Council budget isolated | FAIL: `CancelledStaysCancelled` | 740 | 2,055 | 8 | 11 ms |
| Council PROPOSAL | PASS | 637,710 | 3,929,708 | 31 | 2727 ms |

### Mutants

| Check | Verdict | Distinct | Generated | Depth | Time |
|---|---|---:|---:|---:|---:|
| OneSpawn | FAIL: `OneSpawn` | 5 | 6 | 3 | 8 ms |
| ReplyCancel | FAIL: `NoReplyAfterCancel` | 1,011 | 2,720 | 8 | 7 ms |
| LeaderLive | FAIL: `NoRestartAfterLeaderStops` | 671 | 1,774 | 7 | 7 ms |
| GrantBound | FAIL: `GrantBelongsToAttempt` | 212 | 519 | 6 | 7 ms |
| BudgetFence | FAIL: `CancelledStaysCancelled` | 736 | 2,017 | 8 | 8 ms |
| AttemptIdentity | FAIL: `AttemptOwnsWrite` | 133,290 | 568,524 | 16 | 167 ms |
| LeaderIdentity | FAIL: `LeaderRunOwnsWake` | 1,685 | 4,924 | 8 | 12 ms |
| HandoffRenewal | FAIL: `RenewOnlyWithoutIncrease` | 1,877 | 5,604 | 9 | 12 ms |
