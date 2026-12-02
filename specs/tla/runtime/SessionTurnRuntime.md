# SessionTurnRuntime

The turn and reaper baselines check the current timer callback and reaper
identity guards. The park and permit profiles are separate model probes.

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
| Timer release, land, condemn | `gateway/state.clj:5247-5251,5283-5290,5417-5429,6448-6458` |
| Terminal claim, store, archive, emit | `gateway/state.clj:5124–5175,5352–5385,627–673,6239–6267,6390–6430`; `loop/turn.clj:612–629` |
| Park, forced drain, restart eligibility | `gateway/state.clj:5756–5788,6239–6240,6270–6272,7371–7508,8138–8158` |
| Sample, lock, check, detach, rebuild | `loop/environment.clj:2294–2341,2380–2473,2487–2516` |
| Policy epoch, readiness | `loop/environment.clj:1042–1112`; `python/env.clj:1688–1716` |
| Reaper and explicit close | `loop/environment.clj:1545-1573`; `loop.clj:458–477` |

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

## Guard checks

The backstop passes a callback to the terminal landing path. Only the winner
of the terminal claim runs it. It checks the current turn pin before marking
the environment and before archive releases the run. The two mutants remove
one actual check each: the terminal winner check or the callback pin check.
The claimed stage locates the callback in control flow, not a third source
guard. Session deletion can drop the registry pin before asynchronous
teardown (`gateway/state.clj:11070-11080`).

The idle reaper takes the sampled lock and tests identity again before disposal.
If the successor replaced A with B, the reaper must not dispose B under A's
lock. A second identity check in the cache swap prevents removal of B when
replacement happens during disposal of A.

## Park and terminal ownership

`gateway/state.clj:5180-5197` chooses one winner in the per-turn `.compute`.
The landing path checks the run again within that transition. The park path
publishes its registry fence only after it wins (`:5788-5805`). The checked-in
park configuration explores both orders and checks that a parked run cannot
land or emit an old event. The separate run-check configuration injects a
changed live key between the outer and inner reads to test the inner guard
in isolation. It is an input to the model, not a claim that the park path
installs a successor key without first winning the transition.

## Other model probes

The permit and event-order probes describe schedules of the abstract model.
The checked-in turn and reaper configs do not assert these separate predicates.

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

| Configuration | Verdict | Distinct states |
|---|---|---:|
| `SessionTurnRuntime.cfg` | PASS, exhaustive | 234,109 |
| `SessionTurnRuntime.adversarial.cfg` | PASS, exhaustive | 1,687 |
| `SessionTurnRuntime.park.cfg` | PASS, exhaustive | 21 |
| `SessionTurnRuntime.run-check.cfg` | PASS, exhaustive | 22 |

`CHECK_DEADLOCK FALSE` permits bounded endpoints. The profiles are not a
proof of global progress. A blocked old host thread need not return for a
successor to enter in the rescue profile. The park model assumes a future
gateway has already started when it checks row disposition.

| Mutant | Expected invariant failure |
|---|---|
| `cache_identity` | `NoStaleLockAdmission` |
| `condemn_after_lost_claim` | `NoCondemnWithoutClaim` |
| `condemn_without_pin` | `NoCondemnWithoutPin` |
| `ignore_park_winner` | `NoParkedClaim` |
| `newer_recheck` | `NoResumeOverNewer` |
| `permit_lease` | `PermitConserved` |
| `reap_remove_identity` | `NoRemoveReplacement` |
| `reap_sample_identity` | `NoReapActive` |
| `run_key` | `NoRejectedClaim` |
| `terminal_claim` | `NoDuplicateClaim` |

Run `bin/check-tla --only SessionTurnRuntime`.
