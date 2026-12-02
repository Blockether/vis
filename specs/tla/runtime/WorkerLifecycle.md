# WorkerLifecycle

The ordinary worker and shutdown profiles pass. The compatibility and pin
profiles are a **PROPOSAL**, not a claim about the current worker.

## Shutdown ownership

- `stop-all-workers!` transfers detached futures to stop threads. Each thread
  waits for its spare and stops the result (`python/worker.clj:1631-1649`). The
  bounded join at `:1652-1654` does not cancel those threads. The deadline fault case
  drops cleanup ownership and can leave a late ready spare with no owner.
- `stop!` increases the start generation and blocks admission when it takes
  the key snapshot (`python/worker.clj:1670-1677`). `publish-worker!` checks
  the same generation under the registry lock and stops a rejected result
  (`:1219-1232`). The publication mutant accepts a stale result. The start
  holds the key through that stop attempt (`:1244-1250`). `FinishRejectedStart`
  releases the key when the stop attempt returns. A forced signal need not
  have ended the process (`:998-1014`), so `ProcessExit` can occur before or
  after that return. The early-unlock mutant lets a successor begin before
  the stop attempt returns.

## Model and code map

Line numbers below refer to `src/com/blockether/vis/internal/python/worker.clj`.

| State or action | Source and promise |
|---|---|
| `slot`, `demand`, `policy`, `retired` | 273–343, 451–461, 1244–1275, 1474–1485, 1590–1613. Start and stop share a key lock; a stop can remove the slot without releasing that lock; policy and retirement atom writes outside that lock are separate. A dead worker is not new; a retired key cannot start implicitly. |
| `StartDirect`, `NativeReturn`, `Advance`, `AbandonStart`, `Reap` | 529–603, 798–941, 978–1043. A caller can leave before the native call returns. The late result must not continue to connect. A connect, bootstrap or warm-up failure ends that start. Disposal is separate from the stop attempt. |
| `Refill`, `Take`, `Prune`, `FailSpare` | 1028–1128. Take and prune remove an entry under the same lock, so only one gets the future. A caller that takes a future can wait while another refill starts. A failed or timed-out take can fall back to a fresh start. Prune cannot stop a claimed future. Only a trusted extension record key with the same canonical directory can take a spare. The plain shared trusted key cannot take one. |
| `StartProbe`, `ProbeReply`, `ProbeFinish` | 1147–1197. Liveness of a process is not readiness. Accept a successful reply only if that state is still installed at the validation step. A batch has one deadline, but no atomic validation of all its members. |
| `Publish`, `ProcessExit`, `Sweep`, `SkipSweep` | 1219-1242. Publish only a current start result. An old exit callback cannot sweep a replacement. |
| `SnapshotKeys`, `DrainPool`, `StopDeadline`, `ReturnStop` | 1631-1662,1670-1677. Fence starts while sampling keys, then detach the spare pool. The deadline bounds the join only. |

## Review changes

1. **Keep the key through teardown (today).** `BeginKeyStop` acquires the key. Retirement records its mark and keeps the slot during diagnostics; `EndRetireDiagnostic` then removes the slot. Ordinary stop removes the slot at once. `CaptureStopTree` and `CloseStoppedPeer` run with the key held. `FinishKeyStop` represents the return of `stop-state!` and releases it. `ProcessExit` can run before or after that return; it does not release the key. An exit callback can run only after the key is free. A snapshot stop stays in `stopKeys` until its stop attempt returns, even if its process exits first. `SnapshotKeyGone` covers a key that another stop has already removed (`python/worker.clj:978–1014,1233–1242,1474–1485,1590–1600,1641–1654`).
2. **Pin the selected artifact before spawn (PROPOSAL).** `CaptureSelection` reads the current selection and acquires its pin in the same store operation. After activation, `Collect` must still respect that pin while a start looks for a spare or waits to spawn. `StartDirect` transfers the pin to the new generation in one step. A spare already owns a process pin; the request keeps its own pin until publication or failure, so it can still take the fresh-start path if the wait times out. `NoDemandPin` removes only the collection guard for demand pins; `NoPins` removes only the guard for process pins. The model assumes an atomic store operation; it does not prove a specific installer or collector implements it.
3. **Check spare compatibility (PROPOSAL).** At a spare claim, compare the runtime and artifact pin, the snapshot format, the protocol, the role, the environment and the process-wide `JailGeneration`. The `handoff` profile changes only the artifact revision. `handoff-runtime` switches from Python to Babashka and changes the format with it. The two other profiles change only protocol or environment. Role and canonical directory mismatch use the existing `NoSpareRole` and `NoSpareDir` checks. Jail generation is fixed during one gateway process, so it does not vary in these profiles. An old spare can still be spawning or closing its temporary namespace during activation. Prune can remove a pool entry, not revoke a spare already claimed by a compatible request. A mismatch falls back to fresh start; the stale pool entry can remain until prune.

The `core-babashka` profile starts a sandbox worker with a Babashka pin. A new
artifact can become active before start or replacement. The sandbox still uses
the session pin. `SandboxUsesSessionPin` checks the installed worker. As in
`core`, the jail policy is required and the sandbox does not claim a trusted
spare. The spare comparison is a separate proposal, not a Babashka pool test.

## Bounds and assumptions

- Four named `WorkerIdentity` values: one sandbox, one plain shared trusted worker and two trusted extension keys. Profiles are separate initial cases. `core` enables the sandbox, `shared` enables shared prestart alongside a spare, `pool` enables two distinct directories, and `same-dir` enables two callers for one directory. `shutdown` enables one trusted extension key and one directory. `handoff` enables a shared caller, a trusted extension caller, one directory, two artifact generations and one jail generation.
- Two total `WorkerGeneration` values per main check, not two per key. A mismatch can occur before the new request starts a process. A generation is never reused. This covers replacement, claim plus refill, and competition for a future, but does not cover three resident processes. When the bound blocks a fresh spawn, that demand settles as a model failure, not an implementation capacity limit. There is at most one observed probe and one kept-descendant marker. Multiple waiting callers for one key are represented by attempts to take the same key lock; the model does not check lock waiter counts or their cancellation order.
- Peer RPC, grant capture, extension directory selection and process-wide jail loading are separate models. A closed peer need not imply process exit. Readiness is an observation at an identity check, not a lease; probe cancellation, EOF and request failure are abstract negative settlements. No assertion requires an old transport to settle a new generation. A slot can hold a dead state until disposal. For the spare path, `ready` includes successful close of the temporary namespace. For trusted prestart, the profile exercises the plain shared key only; it does not claim that a record-key prestart that takes a spare can skip its second warm-up.
- Timeouts and failures are steps, not elapsed-time measurements. Process close, destroy and reaping are abstract; no proof of OS signal delivery, owner sweep or descendant cleanup is made. The stop return check uses weak fairness only for `SnapshotKeys`, `DrainPool`, `StopDeadline` and `ReturnStop`: the host thread must run and the join deadline must arrive. It does not assume native spawn, socket writes, warm-up, or OS teardown make progress. In particular, warm-up uses ordinary requests (`:1028–1034`) and the first bootstrap request's reply timeout does not bound its preceding socket write (`worker_peer.clj:145–158`). No unconditional start-settlement property is claimed. Stop diagnostics, individual signals and OS waits are abstract steps; the model checks the lock boundary, not their timing or results.
- The model covers one stop. It does not cover concurrent stop calls or a second full stop cycle after a restart.

## Results

| Configuration | Verdict | Distinct states |
|---|---|---:|
| `WorkerLifecycle.cfg` | PASS, exhaustive | 5,439,960 |
| `WorkerLifecycle.adversarial.cfg` | PASS, exhaustive | 943,609 |
| `WorkerLifecycle.babashka.cfg` | PASS, exhaustive | 10,180,843 |

| Mutant | Expected invariant failure |
|---|---|
| `NoKeyLock` | `UniqueOwner` |
| `NoNative` | `LateNativeNeverConnects` |
| `NoPolicy` | `SandboxNeedsPolicy` |
| `NoProbe` | `ProbeRejectsReplacement` |
| `NoRetirement` | `RetiredCannotStart` |
| `NoSpareDir` | `CompatibleHandOff` |
| `NoSpareRole` | `CompatibleHandOff` |
| `NoSweep` | `SweepIsCurrent` |
| `PublishOldStart` | `NoPublishAfterStop` |
| `UnlockRejectedStartEarly` | `NoStartDuringRejectedTeardown` |

The cases below are in `faults/`.

| Case | Expected invariant failure |
|---|---|
| `DropSpareOwnerAtDeadline` | `LateSpareHasOwner` |
| `NoDemandPin` | `DemandPinProtectsSelection` |
| `NoPins` | `PinsProtectArtifacts` |
| `NoTuple` | `CompatibleHandOff` |
| `NoTempClose` | `ReadyHasClosedWarmup` |

Run `bin/check-tla --only WorkerLifecycle`. The checker does not run process,
native binary, or gateway tests.
