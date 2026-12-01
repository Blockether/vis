# HostTaskSettlement

## Scope

One saved session, one Task per worker generation, one view and one durable Activity row per Task,
and a Task lookup from a different session. The ordinary config uses one worker generation and
one waiter per Task. A second ordinary run exercises two generations with no waiters. The adversarial config uses two generations, two waiters and one abrupt gateway
restart. A Task ticket owns settlement. The session owns the Task. An invocation owns a wait, not
its Task. The activity release callback schedules a separate dispatcher job. It is not the Task row
commit or the event publication.

Code paths below are relative to `src/com/blockether/vis/internal/`, at `4ef6bee6a`.

| Edge | Code |
|---|---|
| Start or await through a scoped host lookup | `python/host.clj:274–333`; `task.clj:36,192–229,324–350,434–473` |
| Detach an invocation's waits | `task.clj:504–523,550–559` |
| Claim, cancel callback, view release and row commit | `task.clj:133–178,262–269,364–391` |
| Sweep and ignore old generation | `python/worker.clj:1130–1140`; `task.clj:577–607` |
| Persist Activity; keep Task history open past the block | `loop/python_exec.clj:333–347,633–637`; `activity/block.clj:124–168,170–195,214–230` |
| Queue Task events and request journal publication | `task.clj:8–26,82–92`; `gateway/state.clj:1299–1325,9439–9443` |
| Recover orphan turns and children at startup | `gateway/server.clj:2528–2540`; `gateway/state.clj:7305–7329` |

## Findings in the current code

### H1. Gateway death can lose the end of a settled Task

1. Start a Task and let the outbox publish `task.started` (`task.clj:192–229`).
2. The worker dies. The sweep removes the live entry, retains a cancel receipt, and queues
   `task.ended` in the outbox (`task.clj:577–599`). A normal completion has the same gap: it
   commits the terminal row, releases waiters, and queues the end (`task.clj:163–178,82–92`).
3. The gateway process dies before the outbox invokes its publisher. The registry and the queued
   job are both in memory (`task.clj:8–26`). No Task end reaches `publish-task!`
   (`gateway/state.clj:9439–9443`).
4. The new gateway repairs turns and children, not Task receipts. Its ready snapshot gets Task
   rows from the new in-memory registry (`gateway/server.clj:870–888`); it cannot report the old
   terminal outcome. The Task events route reads ends from replay or sends a fresh snapshot
   (`gateway/state.clj:1782–1798`; `gateway/server.clj:1467–1478`).

The adversarial trace uses sweep. The isolated one-generation trace uses a normal `done` commit.
This is a loss of the outcome notification, not proof that a client row must spin after a new
snapshot. The snapshot can clear a stale row without telling the client how the Task ended.

### H2. Durable Activity can stay running after gateway restart

1. Admit a Task with an Activity hold. End the initiating block. It excludes held invocations
   from settlement and keeps the dispatcher open (`activity/block.clj:128–168,214–230`).
2. The Task's tool action starts and records a durable `running` row even though its initiating
   block ended (`activity/block.clj:170–195`; `persistance/sqlite/core.clj:8968–9043`).
3. The gateway dies before the tool terminal event or dispatcher release. No callback remains to
   settle that Activity. The startup repair only handles turns and children. The Activity page
   reads the stored rows as-is (`persistance/sqlite/core.clj:9103–9117`).

The isolated `RecoveredActivity` trace reaches restart with the durable row still `running`.
The initiating turn can already be terminal, so fixing orphan turn status alone does not close
this row. This is a persistent status leak, not a claim that the old Task process lives on.

The open-block case needs the same repair: start a durable Activity row and crash before the
block ends. The isolated `AllDeadActivityClosed` trace proves the same stale status in that
case. An unfinished Task with a durable start also has no terminal event after restart. The main
adversarial trace is `Start → PublishStart → Crash → StartGateway`; it fails
`InterruptedStartRepaired` before the settled-outcome trace does.

## Proposed repair and review traces

**PROPOSAL:** Persist the terminal intent before the normal terminal row commit. A worker sweep
that wins the settlement keeps an intent already stored for the Task. Crash can come after the
intent but before the row or journal commit. On restart, plan repair for the dead owner, close its
Activity, append its end by stable Task identity, then acknowledge the append. If a durable start
has no terminal intent, append the interrupted outcome (`cancelled`). These are separate steps.
The model records the intent at crash independently of the recovery data.

- `InterruptStart` leaves a published unfinished start `running` after recovery.
- `RepairOpenBlock` repairs only Activity from an ended block and leaves an open-block row `running`.
- `LoseBeforeReceipt` loses durable intent between the intent store and the normal row commit.
- `DedupEnd` appends twice after the first write succeeds but its reply is lost. `OnePublishedEnd`
  counts durable appends, separate from `OneEnd`, which counts local settlements.
- `DeadOwner` lets the scanner claim a repair for the fresh gateway owner. `StableKey` uses the new
  Task with the same displayed ID as the key for an old append (`task.clj:8,204–217` at baseline).
- `CurrentOwner`: A worker dies, is swept, and is replaced. A repeat exit notification from the
  old worker sweeps its running successor when the identity check is absent. Worker death does not
  depend on replacement or on an unused generation. The final-generation baseline trace sweeps
  with `MaxOwners = 1`. The sweep captures waits, removes the live row, and queues its end before
  `SweepCleanup` releases the captured waits and view. A claimed settlement keeps its own release.

## Assumptions

- `WorkerLifecycle` owns the identity check and process replacement. The model checks one death
  per generation and a late notification after replacement. It does not prove process reap.
- `GatewayJournal` owns durability once publication reaches it. Proposed replay uses one stable
  internal identity per Task, including the gateway incarnation. Only the displayed ID can repeat.
  The one-crash profile with reuse admits one fresh running Task. It does not run the full fresh
  Task lifecycle or prove concurrent recovery by multiple gateways, recovery through another crash,
  journal retention, corrupt writes, or replay cursor repair.
- `HostCallRPC` owns transport cancellation. Wait removal does not interrupt the Task. A normal
  terminal row commit releases its waits under the lock. A sweep releases captured waits outside
  the registry lock. Neither rule proves that the guest can still receive a reply.
- The ordinary manual completion path waits for the cancel callback. External settlement and
  callback failure are out of scope, as are forced cancellation of specific tools and the race
  during start between registration and hold admission. Work may stay pending forever.
- The ordinary checks assume weak fairness for publication, Activity dispatch and sweep cleanup.
  The recovery-drain checks assume weak fairness for scan, repair, append, acknowledge, and finish.
  Each write that occurs succeeds. The model can lose one append acknowledgment per Task, not
  lose storage or fail a repair write. It does not assume tool completion or cancel callback return.

## Checks

`HostTaskSettlement.cfg` uses `FairSpec`, no gateway crash, one worker generation and one waiter.
The ordinary replacement run sets `MaxOwners = 2`, `MaxWaiters = 0`. The adversarial file uses two
worker generations, two waiters, a gateway crash, and no repair. To isolate a baseline finding, keep
only `TypeOK` and the named invariant. For the final worker sweep set `MaxOwners = 1`; for the
normal completion also set `AllowWorkerDeath = FALSE`. For the Activity two cases use the
adversarial bounds without further changes.

The proposal uses the adversarial config with `RepairOnStart = TRUE` and `MaxOwners = 1`.
The two-waiter run keeps `Spec`. The recovery-drain run uses `RecoverySpec`, adds
`PROPERTY RecoverySettles`, and sets `MaxWaiters = 0`. The reused-ID run also sets `ReuseId = TRUE`
and `AllowWorkerDeath = FALSE`. All runs used `vis_everystate.check`. Depth includes the initial
state. The time is the checker time rounded up. Failure counts are search prefixes.

| Check | Verdict | Distinct | Generated | Depth | Time |
|---|---|---:|---:|---:|---:|
| Host ordinary | PASS | 3,843 | 22,899 | 15 | 86 ms |
| Host adversarial | FAIL: `InterruptedStartRepaired` | 149 | 336 | 5 | 8 ms |
| Host final worker-sweep end isolated | FAIL: `RecoveredTerminal` | 1,124 | 4,166 | 7 | 66 ms |
| Host normal end isolated | FAIL: `RecoveredTerminal` | 981 | 4,372 | 8 | 24 ms |
| Host detached Activity isolated | FAIL: `RecoveredActivity` | 662 | 2,240 | 6 | 10 ms |
| Host open Activity isolated | FAIL: `AllDeadActivityClosed` | 243 | 662 | 5 | 8 ms |
| Host PROPOSAL two waiters | PASS | 31,274 | 139,563 | 23 | 58 ms |
| Host PROPOSAL recovery drain | PASS | 6,466 | 23,383 | 21 | 36 ms |
| Host PROPOSAL reused display ID | PASS | 8,078 | 28,035 | 23 | 62 ms |
| Host ordinary replacement | PASS | 1,275,262 | 9,347,058 | 28 | 16914 ms |

### Mutants

| Check | Verdict | Distinct | Generated | Depth | Time |
|---|---|---:|---:|---:|---:|
| OneEnd | FAIL: `OneEnd` | 287 | 893 | 6 | 11 ms |
| OneRelease | FAIL: `OneRelease` | 102 | 242 | 5 | 9 ms |
| SessionScope | FAIL: `SessionScoped` | 9 | 12 | 3 | 9 ms |
| CurrentOwner | FAIL: `OldSweepCannotStopNew` | 326 | 1,130 | 6 | 8 ms |
| ManualWait | FAIL: `ManualInterruptBeforeCommit` | 497 | 1,745 | 6 | 9 ms |
| DetachOnly | FAIL: `DetachKeepsTask` | 38 | 63 | 4 | 10 ms |
| KeepEndIntent | FAIL: `RecoveredTerminal` | 6,187 | 30,113 | 14 | 27 ms |
| RepairActivity | FAIL: `RecoveredActivity` | 11,790 | 59,744 | 11 | 30 ms |
| InterruptStart | FAIL: `InterruptedStartRepaired` | 7,342 | 34,449 | 10 | 22 ms |
| RepairOpenBlock | FAIL: `AllDeadActivityClosed` | 8,484 | 41,481 | 10 | 24 ms |
| DedupEnd | FAIL: `OnePublishedEnd` | 4,523 | 19,921 | 9 | 18 ms |
| DeadOwner | FAIL: `DeadOwnerOnly` | 56 | 128 | 4 | 7 ms |
| StableKey | FAIL: `StableRepairIdentity` | 465 | 1,601 | 8 | 8 ms |
| LoseBeforeReceipt | FAIL: `IntentSurvives` | 11,783 | 60,062 | 11 | 24 ms |
