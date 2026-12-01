# WorkerLifecycle

**Today:** the ordinary worker profiles pass. The shutdown profile has two source-confirmed failures.
**PROPOSAL:** the compatibility and artifact-pin profile passes at the stated bound. It is not a claim about today’s worker.

## Findings in today’s code

1. **A spare can become ready with no owner.** A refill starts a trusted spare. Native start, connect and bootstrap finish. Warm-up starts to close its temporary namespace but does not get its reply yet (`python/worker.clj:939–954,961–966`). `stop!` removes the future from `spares`, takes the worker-key snapshot and reaches its deadline. The stop thread's own timed dereference returns nil; it neither stops the worker nor arranges a late stop (`:1529–1548`). Then the close replies. The spare future returns a live worker, but no pooled, claimed or installed entry refers to it. This violates `LateSpareHasOwner`. The `await-spare` cancellation and timeout paths, in contrast, call `stop-spares!`, which waits for the future in the background (`:970–978,998–1003`). The trace permits a slow but successful close; these warm-up RPCs have no timeout argument, and `worker_peer.clj:132–158` does not time out that arity. The outer join deadline and the individual spare wait are separate. The trace orders the join deadline first because the spare stop thread starts after `stop!` sets that deadline.
2. **An earlier start can publish after `stop!` returns.** A caller takes its key lock and starts a fresh trusted worker. It has the ready process but has not called `publish-worker!` (`python/worker.clj:1130–1167`). `stop!` drains the spare pool, reads `(keys @workers)`, and never starts a stop thread for the absent key (`:1529–1548`). It returns after resetting the policy and retirement tables (`:1550–1563`). The caller then publishes its worker. This violates `NoPublishAfterStop`. The check records only starts already in flight and missing from the snapshot; it does not count a new call that begins after return.

These are worker cleanup gaps, not proof of a persistent orphan. Production callers run during JVM shutdown (`python/worker.clj:598–607`, `gateway/server.clj:2996–3019`). The outer gateway can drain work. Host exit, EOF or later cleanup can end the process. The jail owner sweep is separate: a trusted worker passes no policy (`python/worker.clj:425–437`), so the managed launch does not create a fresh confinement owner claim (`sandbox/jail.clj:688–708`). No claim is made about a particular OS after exit.

## Model and code map

Line numbers below refer to `src/com/blockether/vis/internal/python/worker.clj` at `1d3f234b2`.

| State or action | Source and promise |
|---|---|
| `slot`, `demand`, `policy`, `retired` | 273–343, 413–437, 1143–1192, 1366–1377, 1482–1504. Start and stop share a key lock; a stop can remove the slot without releasing that lock; policy and retirement atom writes outside that lock are separate. A dead worker is not new; a retired key cannot start implicitly. |
| `StartDirect`, `NativeReturn`, `Advance`, `AbandonStart`, `Reap` | 473–562, 709–852, 889–925. A caller can leave before the native call returns. The late result must not continue to connect. A connect, bootstrap or warm-up failure ends that start. Disposal is separate from the stop attempt. |
| `Refill`, `Take`, `Prune`, `FailSpare` | 927–1039. Take and prune remove an entry under the same lock, so only one gets the future. A caller that takes a future can wait while another refill starts. A failed or timed-out take can fall back to a fresh start. Prune cannot stop a claimed future. Only a trusted extension record key with the same canonical directory can take a spare. The plain shared trusted key cannot take one. |
| `StartProbe`, `ProbeReply`, `ProbeFinish` | 1041–1108. Liveness of a process is not readiness. Accept a successful reply only if that state is still installed at the validation step. A batch has one deadline, but no atomic validation of all its members. |
| `Publish`, `ProcessExit`, `Sweep`, `SkipSweep` | 1130–1192. Install after bootstrap and required warm-up. Exit runs later and under the key lock. An old callback cannot sweep work for a replacement in that key. |
| `DrainPool`, `SnapshotKeys`, `StopSnapshotKey`, `SnapshotKeyGone`, `SpareStopTimeout`, `StopDeadline`, `ReturnStop` | 1523–1563. Shut down the pool first, take a separate snapshot of installed keys, then try to stop each key. The bounded join does not block a start on a different key or cancel a stop thread. Kept descendants have a stop-attempt marker, not a proof of process death. |

## Review changes

1. **Keep the key through teardown (today).** `BeginKeyStop` acquires the key. Retirement records its mark and keeps the slot during diagnostics; `EndRetireDiagnostic` then removes the slot. Ordinary stop removes the slot at once. `CaptureStopTree` and `CloseStoppedPeer` run with the key held. `FinishKeyStop` represents the return of `stop-state!` and releases it. `ProcessExit` can run before or after that return; it does not release the key. An exit callback can run only after the key is free. A snapshot stop stays in `stopKeys` until its stop attempt returns, even if its process exits first. `SnapshotKeyGone` covers a key that another stop has already removed (`python/worker.clj:889–925,1134–1140,1366–1377,1482–1492,1538–1552`).
2. **Pin the selected artifact before spawn (PROPOSAL).** `CaptureSelection` reads the current selection and acquires its pin in the same store operation. After activation, `Collect` must still respect that pin while a start looks for a spare or waits to spawn. `StartDirect` transfers the pin to the new generation in one step. A spare already owns a process pin; the request keeps its own pin until publication or failure, so it can still take the fresh-start path if the wait times out. `NoDemandPin` removes only the collection guard for demand pins; `NoPins` removes only the guard for process pins. The model assumes an atomic store operation; it does not prove a specific installer or collector implements it.
3. **Vary each relevant compatibility field (PROPOSAL).** At a spare claim, compare runtime ID, artifact generation, protocol, role, environment and the process-wide `JailGeneration`. The `handoff` profile changes artifact generation alone. The three other hand-off profiles change runtime ID, protocol or environment alone. Role and canonical directory mismatch use the existing `NoSpareRole` and `NoSpareDir` checks. Jail generation is fixed during one gateway process, so it does not vary in these profiles. An old spare can still be spawning or closing its temporary namespace during activation. Prune can remove a pool entry, not revoke a spare already claimed by a compatible request. A mismatch falls back to fresh start; the stale pool entry can remain until prune.

## Bounds and assumptions

- Four named `WorkerIdentity` values: one sandbox, one plain shared trusted worker and two trusted extension keys. Profiles are separate initial cases. `core` enables the sandbox, `shared` enables shared prestart alongside a spare, `pool` enables two distinct directories, and `same-dir` enables two callers for one directory. `shutdown` enables one trusted extension key and one directory. `handoff` enables a shared caller, a trusted extension caller, one directory, two artifact generations and one jail generation.
- Two total `WorkerGeneration` values per main check, not two per key. Each one-field slice other than artifact generation uses one generation; the mismatch can happen before the new request spawns. A generation is never reused. This covers replacement, claim plus refill, and competition for a future, but does not cover three resident processes. When the bound blocks a fresh spawn, that demand settles as a model failure, not an implementation capacity limit. There is at most one observed probe and one kept-descendant marker. Multiple waiting callers for one key are represented by attempts to take the same key lock; the model does not check lock waiter counts or their cancellation order.
- Peer RPC, grant capture, extension directory selection and process-wide jail loading are separate models. A closed peer need not imply process exit. Readiness is an observation at an identity check, not a lease; probe cancellation, EOF and request failure are abstract negative settlements. No assertion requires an old transport to settle a new generation. A slot can hold a dead state until disposal. For the spare path, `ready` includes successful close of the temporary namespace. For trusted prestart, the profile exercises the plain shared key only; it does not claim that a record-key prestart that takes a spare can skip its second warm-up.
- Timeouts and failures are steps, not elapsed-time measurements. Process close, destroy and reaping are abstract; no proof of OS signal delivery, owner sweep or descendant cleanup is made. The stop return check uses weak fairness only for `SnapshotKeys`, `StopDeadline` and `ReturnStop`: the host thread must run and the join deadline must arrive. It does not assume native spawn, socket writes, warm-up, or OS teardown make progress. In particular, warm-up uses ordinary requests (`:939–945`) and the first bootstrap request's reply timeout does not bound its preceding socket write (`worker_peer.clj:145–158`). No unconditional start-settlement property is claimed. Stop diagnostics, individual signals and OS waits are abstract steps; the model checks the lock boundary, not their timing or results.
- The current `stop!` model covers one call and leaves outer gateway admission and hook ordering open. Absence of new admission after shutdown would not alone fix either trace: both start before the worker snapshot. Concurrent hook invocations and a restart after shutdown are not modeled.

## Results

EveryState 0.4.9, one search worker. A failed check stops at the first trace; its counts are not the full graph. Depth includes the initial state.

| Check | Bound | Verdict | Distinct | Generated | Depth | Time (ms) |
|---|---:|---|---:|---:|---:|---:|
| `WorkerLifecycle.cfg` | 2 | **PASS**, exhaustive | 5,439,960 | 32,137,950 | 41 | 171,478.4 |
| `WorkerLifecycle.adversarial.cfg` | 2 | **FAIL** `LateSpareHasOwner` | 6,779 | 26,568 | 12 | 100.1 |
| Shutdown snapshot (inline cfg) | 2 | **FAIL** `NoPublishAfterStop` | 5,112 | 19,004 | 12 | 70.9 |
| Shutdown return (inline cfg) | 2 | **PASS** `ShutdownSettles`, exhaustive | 1,171,460 | 6,553,457 | 42 | 27,402.8 |
| PROPOSAL artifact generation (inline cfg) | 2 | **PASS**, exhaustive | 10,147,515 | 60,683,736 | 45 | 284,493.9 |
| PROPOSAL runtime ID (inline cfg) | 1 | **PASS**, exhaustive | 71,760 | 352,017 | 28 | 1,369.5 |
| PROPOSAL protocol (inline cfg) | 1 | **PASS**, exhaustive | 71,760 | 352,017 | 28 | 1,383.1 |
| PROPOSAL environment (inline cfg) | 1 | **PASS**, exhaustive | 71,760 | 352,017 | 28 | 1,385.8 |
| `NoNative` | 1 | **FAIL** `LateNativeNeverConnects` | 21 | 52 | 8 | 2.3 |
| `NoPolicy` | 1 | **FAIL** `SandboxNeedsPolicy` | 7 | 16 | 4 | 2.2 |
| `NoKeyLock` | 2 | **FAIL** `UniqueOwner` | 27 | 72 | 8 | 2.6 |
| `NoTuple` (PROPOSAL) | 2 | **FAIL** `CompatibleHandOff` | 432 | 1,196 | 6 | 6.7 |
| `NoProbe` | 2 | **FAIL** `ProbeRejectsReplacement` | 9,073 | 44,420 | 25 | 125.5 |
| `NoDemandPin` (PROPOSAL) | 1 | **FAIL** `DemandPinProtectsSelection` | 101 | 208 | 5 | 3.2 |
| `NoSweep` | 2 | **FAIL** `SweepIsCurrent` | 7,067 | 34,366 | 24 | 99.6 |
| `NoPins` (PROPOSAL) | 2 | **FAIL** `PinsProtectArtifacts` | 81 | 184 | 4 | 3.1 |
| `NoTempClose` | 1 | **FAIL** `ReadyHasClosedWarmup` | 548 | 1,746 | 7 | 8.9 |
| `NoSpareDir` | 1 | **FAIL** `CompatibleHandOff` | 46 | 74 | 4 | 2.5 |
| `NoRetirement` | 2 | **FAIL** `RetiredCannotStart` | 786 | 2,866 | 16 | 12.2 |
| `NoSpareRole` | 1 | **FAIL** `CompatibleHandOff` | 18 | 29 | 4 | 2.2 |
| `NoTuple` (runtime ID, PROPOSAL) | 1 | **FAIL** `CompatibleHandOff` | 425 | 1,031 | 6 | 6.1 |
| `NoTuple` (protocol, PROPOSAL) | 1 | **FAIL** `CompatibleHandOff` | 425 | 1,031 | 6 | 6.1 |
| `NoTuple` (environment, PROPOSAL) | 1 | **FAIL** `CompatibleHandOff` | 425 | 1,031 | 6 | 5.9 |

Without the key lock, two starts own a process for the same key. Without the retirement or policy guard, a retired key can begin a start or a sandbox can submit a spawn without a policy. Without the role check, the plain shared worker takes an extension spare; without the directory check, a trusted extension takes the other directory's spare. Without the probe check, a saved successful reply is accepted after the replacement is installed. Without the exit check, an old callback sweeps replacement work. Without the native claim check, a spawn returned after abandonment can continue to connect. Without the proposed tuple check, a new selection takes an old spare. Without the process-pin check, collection can remove the spare’s artifact. Without the demand-pin check, collection can remove a captured selection before any process starts. Without the close check, a spare is ready before it closes the temporary namespace.

### Run the checks

Run this from `~/vis-everystate`. The mutant modules import the baseline from the given module directory; each mutant configuration changes one guard to `FALSE` and checks its target property.

```sh
PYTHONPATH=src .venv/bin/python - <<'PY'
from pathlib import Path
from everystate import check as check_module
from vis_everystate import check

root = Path.home() / "vis/specs/tla/runtime"
model = root / "WorkerLifecycle.tla"
base = model.with_suffix(".cfg").read_text()
adversarial = root / "WorkerLifecycle.adversarial.cfg"
shutdown = adversarial.read_text()
snapshot = shutdown.replace("LateSpareHasOwner", "NoPublishAfterStop")
progress = (shutdown.replace("INIT Init\nNEXT Next", "SPECIFICATION StopSpec")
            .replace("    LateSpareHasOwner\n", "") + "PROPERTY ShutdownSettles\n")
hand_off = (base.replace('{"core", "shared", "pool", "same-dir"}', '{"handoff"}')
            + "    PinsProtectArtifacts\n    DemandPinProtectsSelection\n")
fields = ("handoff-runtime", "handoff-protocol", "handoff-environment")

def row(name, v):
    print(name, v.status, v.property, v.distinct, v.generated, v.depth,
          round(v.duration_ms, 1), flush=True)
    if v.status not in {"ok", "invariant"}:
        print(v.message, flush=True)

for name, cfg in [("adversarial", adversarial), ("snapshot", snapshot), ("progress", progress)]:
    v = check(model, config=cfg, workers=1, diagram=False)
    row(name, v)
    if v.story:
        print(' | '.join(step.split(':')[0] for step in v.story), flush=True)
for spec in sorted((root / "mutants").glob("WorkerLifecycle_*.tla")):
    row(spec.stem, check_module(spec, module_dirs=[root], workers=1))
for field in fields:
    spec = root / 'mutants/WorkerLifecycle_NoTuple.tla'
    cfg = spec.with_suffix('.cfg').read_text().replace('{"handoff"}', '{"'+field+'"}').replace('MaxWorkers = 2', 'MaxWorkers = 1')
    row('NoTuple '+field, check_module(spec, config=cfg, module_dirs=[root], workers=1))
for name, cfg in [("baseline", None), ("handoff", hand_off)] + [
        (field, hand_off.replace('{"handoff"}', '{"'+field+'"}').replace('MaxWorkers = 2', 'MaxWorkers = 1')) for field in fields]:
    row(name, check(model, config=cfg, workers=1, diagram=False))
PY
```

The findings were checked against the source. No Clojure, OS process, native binary or gateway tests ran. No production files were changed.
