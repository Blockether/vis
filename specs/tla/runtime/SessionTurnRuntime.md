# SessionTurnRuntime

The model checks the current code. Proposed changes are separate and are not
in the baseline. No runtime code changed. Source anchors refer to engine
commit `7b8f03583`.

## State and limits

- One `SessionId`. The turn and reaper profiles use two turn IDs with one
  `TurnRunKey` each. The park profile uses two keys for one resumable ID and
  the durable position of one newer turn. `0` is the park fence, not a key.
- One execution permit and at most one queued successor. The successor can
  arrive before or after a user cancel. The model drops the first case and
  permits the second. A failure permits explicit resume, not automatic drain.
  A fresh submission can reserve the slot after archive but before the old
  terminal event. Queue drain after the terminal remains a separate action.
- `EnvLimit = 2` permits two environment generations. Build uses a new lock;
  policy recycle uses the previous lock. The old thread can keep its own lock
  after detach. `retired` includes sandbox retirement; only `disposed` means
  full environment disposal. The model starts with one cached entry in the
  live profiles. `ready` includes an environment whose sandbox is not yet built.
- The model separates terminal claim, durable write attempt, registry release,
  event emission, and permit release. A failed durable write does not by itself
  prevent registry release. It does not merge the run-key read with the claim
  CAS or the cache read with the reaper lock.
- One user cancel and one selected timer in each live profile. The source
  can also arm a second, capacity-blind timer. A pending launch uses only that
  capacity-blind timer; an active launch can use the lease-aware timer. The
  model does not check competition between these two timers. The park profile
  uses one forced-drain timer and one restart. The restart stops all old JVM
  threads. The canonical and pending row already exist before the park race;
  writing a clean pending row or keeping a forced row has the same eligibility
  here. A missing row, retry exhaustion, and Council-specific launch are out
  of scope. An old claim in the model does not run in the new process.
- No permit contention between sessions. The semaphore acquire, lease flag
  set and execution count increment are separate steps. Release also separates
  the flag CAS, count decrement and semaphore release. `PermitConserved`
  counts the physical semaphore, not the flag or the execution count.
  It is not a progress claim. Failure, close, and reload inputs are bounded.
  The explicit `Close` action is the engine close call, not the gateway busy
  gate for view closure. It permits the bounded force-dispose path.
- This is not a proof of strong isolation for callbacks, of kernel policy,
  or of snapshot fidelity. It does not model live grant updates, trusted
  context leases, every queue path, journal delivery, or child task settle.

## Code map and hand-offs

Paths in this section are relative to `src/com/blockether/vis/internal/`.

| Model action | Code |
| --- | --- |
| Queue, direct submit, admit, cancel | `gateway/state.clj:6618–6665,6787–6824,6900–6950,6982–7031,7064–7088,7992–8022` |
| Worker vs cancel hook, semaphore, lease, count | `gateway/state.clj:780–799,6483–6507,6529–6572` |
| Timer release, land, condemn | `gateway/state.clj:5244–5267`; `loop/environment.clj:2401–2414` |
| Terminal claim, store, archive, emit | `gateway/state.clj:5124–5175,5352–5385,627–673,6239–6267,6390–6430`; `loop/turn.clj:612–629` |
| Park, forced drain, restart eligibility | `gateway/state.clj:5756–5788,6239–6240,6270–6272,7371–7508,8138–8158` |
| Sample, lock, check, detach, rebuild | `loop/environment.clj:2294–2341,2380–2473,2487–2516` |
| Policy epoch, readiness | `loop/environment.clj:1042–1112`; `python/env.clj:1688–1716` |
| Reaper and explicit close | `loop/environment.clj:1425–1463,1525,1558`; `loop.clj:458–477` |

- **WorkerLifecycle:** Detach retires the captured sandbox but does not wait
  for the old host thread, or fully dispose its environment.
- **BlockExecution:** Turn send and single-block eval use the same lock.
  The gateway permit does not prove that the old thread released that lock.
- **HostCallRPC:** An old host callback can still exist after the terminal.
  Callback effect guards must be checked in that model.
- **ExtensionReload:** Between-turn readiness can reject a live trusted
  worker. A readiness test does not start a worker.
- **SandboxGrantEpoch:** Settings reload and the live grant have different
  epochs. A changed settings policy recycles before entry in this model.

## Counterexamples in the current code

### The backstop marks the successor's environment

`NoSuccessorCondemn` fails in 17 steps. The backstop reads the old pin.
The cancel hook claims the terminal and clears the pin in archive. A new
submission reserves the idle slot and enters the environment before the old
terminal event. The timer loses the terminal claim but still condemns the
entry that run 2 now owns. It can also mark the successor after a successful
backstop landing and queue drain.

`NoFreshSuccessorCondemn` fails in 18 steps: a policy reload before run 2
enters makes run 2 recycle the entry under its lock. The old timer then
marks this new generation, not even the entry that existed before landing.
The shortest traces use a failed durable write. The mark does not depend on
a write failure.

`gateway/state.clj:5251–5267` checks the pin before `land!`, not after it;
`:6414–6430` calls the archive and queue drain, and `:6635–6663` launches
asynchronously. `loop/environment.clj:2411–2414` looks up the current entry
by session only. The finding is a wrong mark, not immediate disposal.

**PROPOSAL:** Give the timer ownership of the exact old entry before session
handoff. Do not condemn an entry that belongs to the successor.

### The reaper can dispose a locked successor environment

`NoReapActive` fails in 37 steps. The reaper samples A. The old timer
releases capacity, lands the terminal and condemns A. The old thread unlocks
A. The reaper locks A but has not yet read its disposal target. The successor
times out on the reaper's lock, detaches A and builds B. The reaper reads B.
The successor locks and enters B, then the reaper disposes B under A's lock.

`NoRemoveReplacement` fails in 34 steps. The reaper locks condemned A,
reads A as the disposal target and disposes A. Before the cache removal, the
successor times out on A's lock, detaches A and puts B in the cache. The
reaper then removes B with the unconditional `dissoc`, without disposing B.
The reaper keeps A's lock through its final removal.

`loop/environment.clj:1436–1451` uses the lock of the first read but computes
idleness from the second read. Lines `1453–1462` test neither entry nor lock
identity. Memory or session pressure passes a zero idle limit (`:1525,1558`),
so B need not be old. This trace has no live Task. Ordinary reload cleanup
already checks lock identity at `:1084–1091`.

**PROPOSAL:** Recheck ownership under the captured lock, and make cache
removal conditional on the entry that the reaper acts on.

### A checked old run can claim after the park fence

`NoParkedClaim` fails in 4 steps: force-drain cancel, old backstop reads key 1,
worker installs the park fence, old backstop gets the claim. In 6 steps the
backstop also writes the terminal row and emits the event (`NoOldParkedEvent`).
The park flag remains, but the next process drops recovery because the
canonical row no longer says `running`.

`gateway/state.clj:8155–8158` fires the drain token; the launch hook at
`:6551–6572` can arm the timer. `:5159` checks the run key separately from
`:5171–5175`, which commits the claim. `:5763–5775` can park in between. The
archive rejects the parked record at `:645–665`, but the forced DB write and
terminal emission at `:6414–6429` do not require a successful archive.
`:7408–7412` drops the non-running row after restart. A claim taken before
parking also needs a rule on whether its durable write or the park wins.

**PROPOSAL:** Order the park fence and the terminal claim under one ownership
transition. Specify which action wins if a claim already exists.

### The timer can miss an acquired permit

`NoMissedAbandon` fails in 4 steps. The worker takes the semaphore slot
but has not set `permit-held?`. The cancel timer runs its release CAS. The
CAS sees false, so it leaves the slot held and continues to the terminal
path. The worker can release after it resumes and unwinds; this trace does
not prove a permanent leak.

`NonnegativeExecuting` fails in 6 steps. If the timer instead wins after
the flag set but before the worker increments `turns-executing`, the timer
decrements the count to -1. This is a diagnostic count; its value does not
control semaphore admission.

`gateway/state.clj:780–794,6505–6507` separates acquire, flag and count.
`:5244–5252,6490–6496,796–799` permits both release schedules. The model
assumes the worker can stay paused past the timer grace.

**PROPOSAL:** Give one cancellable ownership transition control of acquisition
and abandonment, with a rule for a cancelled worker that acquires late.
Do not use the execution count as a permit record.

### A direct submit need not wait for terminal publication

`NoDirectBeforeEmit` fails in 6 steps. Archive clears the old pin, so a
concurrent direct submit can reserve the slot before the old worker appends
the terminal event. `gateway/state.clj:642–665,6982–7031,7064–7088`. This
trace shows the current order; it is not a new event-order requirement.

## Checker results

Everystate, one search worker. Counts are distinct / generated. Failure counts
are the prefix checked before finding the counterexample, not exhaustiveness.
`CHECK_DEADLOCK FALSE` allows bounded endpoints. The checks do not prove global
absence of deadlock; the two liveness properties check only the named outcomes.

| Check | Verdict | States | Depth | Time |
| --- | --- | ---: | ---: | ---: |
| `SessionTurnRuntime.cfg` | FAIL `NoSuccessorCondemn` | 17,718 / 52,599 | 18 | 218 ms |
| `SessionTurnRuntime.adversarial.cfg` | FAIL `NoReapActive` | 675 / 1,641 | 38 | 8.5 ms |
| `turn`, fresh-generation mark | FAIL `NoFreshSuccessorCondemn` | 22,217 / 65,670 | 19 | 262 ms |
| `turn`, timer sees no lease | FAIL `NoMissedAbandon` | 109 / 232 | 5 | 2.8 ms |
| `turn`, execution count | FAIL `NonnegativeExecuting` | 389 / 1,004 | 7 | 4.9 ms |
| `turn`, direct submit order witness | FAIL `NoDirectBeforeEmit` | 326 / 798 | 7 | 4.5 ms |
| `reaper`, unconditional removal | FAIL `NoRemoveReplacement` | 423 / 976 | 35 | 5.9 ms |
| `park`, park fence | FAIL `NoParkedClaim` | 12 / 14 | 5 | 2.0 ms |
| `park`, old terminal event | FAIL `NoOldParkedEvent` | 23 / 27 | 7 | 2.0 ms |
| `turn`, remaining safety | PASS `NoDuplicateClaim`, `PermitConserved`, `NoStaleLockAdmission` | 345,842 / 1,112,753 | 48 | 4,572 ms |
| `park`, remaining safety and fate | PASS `NoRejectedClaim`, `NoResumeOverNewer`, `ParkFate` | 41 / 45 | 10 | 2.2 ms |
| `rescue`, permit and fresh entry | PASS `PermitConserved`, `FreshAfterWedge` | 60 / 75 | 42 | 2.8 ms |

The `rescue` profile requires one wedged old owner that registered its lease
before it entered the environment, a permitted post-cancel submission, a
successful terminal landing and a successful build.
Under weak fairness of permitted worker, timer, archive and entry steps, run 2
can enter while run 1 still holds A's old lock. The model does not require the
old thread to return. The reaper profile lets it thaw after B starts.
`ParkFate` assumes a future gateway has already started and the permitted
resume or rejection steps are weakly fair. It checks row disposition, not
successful completion of the resumed application work.

### Mutants

Each mutant is a self-contained copy so it can run directly through `t.check`.
In addition to the module name, each copy changes only the guard shown here.

| Removed guard | Failing invariant and trace | States | Time |
| --- | --- | ---: | ---: |
| `cache_identity`: entry equality after lock | `NoStaleLockAdmission`: sample A, close A, lock A, accept A | 1,085 / 3,081 | 12.0 ms |
| `newer_recheck`: newer row check after reserve | `NoResumeOverNewer`: check old row, newer completes, reserve and resume old | 29 / 33 | 2.1 ms |
| `permit_lease`: one-shot release test | `PermitConserved`: timer returns permit, old unwind returns it again | 11,402 / 34,383 | 132 ms |
| `run_key`: honor the key read | `NoRejectedClaim`: park, read rejection, claim anyway | 12 / 13 | 2.0 ms |
| `terminal_claim`: only one claim for the run | `NoDuplicateClaim`: cancel hook and timer both claim | 320 / 775 | 4.3 ms |

### Repeat the check

From `~/vis-everystate`, set `PYTHONPATH=src`. In `.venv/bin/python`, run
`t.check(path, workers=1)` where `t` is `vis_everystate` and `path` is the
absolute `.tla` path. Pass `config=...` for the adversarial cfg or inline
text. For the extra profiles, use the same constants and `TypeOK` check as
in the baseline cfg. Set `Profile` to the value in the table and list only
the named invariants. Use `SPECIFICATION ParkSpec` and `PROPERTY ParkFate`
for the park progress check, or `SPECIFICATION RescueSpec` and
`PROPERTY FreshAfterWedge` for rescue, in place of `INIT` and `NEXT` for
these two checks. Include `CHECK_DEADLOCK FALSE`.
