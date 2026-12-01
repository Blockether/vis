# HostCallRPC

## Result

The baseline passes for the bounded properties of the current code. The adversarial configuration finds a gap in
Task `:cancel`: the worker can acknowledge the interrupt, but an earlier callback can stay outside the cancel reply
claim. All eight mutants fail on their intended properties.

## Code map and fidelity changes

The Vis paths below are under `src/com/blockether/vis/internal/`. The runtime paths are from the Vis pin `6f482ae`.

| Behavior | Model steps and code |
|---|---|
| Peer admission and revocation | `Assign`, `Revoke`; `python/worker.clj:807–817,1198–1221` |
| Callback registration and execution | `GuestRegister`, `GuestWrite`, `PumpSubmit`, `StartHandler`, `EnterServing`; `Worker.java:119–132,264–295`; `python/worker_peer.clj:174–186`; `python/worker.clj:248` |
| Authorization and effect | `Authorize`, `Effect`; `python/worker.clj:207–259`; `python/host.clj:335–386` |
| Direction-local waits and nested work | `PickWork`, `RegisterWork`, `ReadWork`, `GuestAnswersWork`, `PumpWorkReply`, `LocalCancelWait`; `python/worker_peer.clj:132–192`; `Worker.java:298–330` |
| Separate EOF observations | `LoseTransport` leaves both maps alone. `ObserveHostEOF` and `ObserveGuestEOF` drain only their own waits. The host can drain first, or the guest can drain first. `StopHostWorkers` then `StopHostWriter` model the shutdown order. `DrainForStop` models the extra host drain before a lifecycle close. See `python/worker_peer.clj:195–200`, `Worker.java:333–338`, `python/worker.clj:889–909`. |
| Registration and write races at EOF | A running handler can insert in `:serving` after executor shutdown. A caller that picked the old peer before EOF may register after the host drain. A pre-shutdown write stays in the queue; submission after writer shutdown throws. A preselected old call can also finish on the old peer after replacement. See `python/worker_peer.clj:62–76,132–152,195–200`, `python/worker.clj:248`. |
| Writer order | Host work, interrupts and callback replies share a FIFO writer queue. A writer step flushes only the head. Separate FIFO streams give each pump the order of whole lines sent to it. On the guest side a write models one acquisition of the writer lock plus a flush. See `python/worker_peer.clj:50–79`, `Worker.java:264–277`. |
| Serial cancel replies | `ClaimCancelReplies` removes the full matching set from `:serving` in one step. The cancel loop interrupts the first claimed handler, submits its error, and waits for that write before moving to the next. If the write throws, the loop stops; later IDs in the batch stay claimed. Normal replies can enter the writer queue between writes in the cancel loop. See `python/worker.clj:259–269`. |
| Negative acknowledgement | `InjectOrReject` returns false if the guest call is absent. The control future still claims callback replies in `finally`. After a false result, `WaitToRetry` and `RetryCancel` model the delay, a new read of the host frame, and a fresh snapshot and request. The guest call can start or end independently of this retry. See `Worker.java:206–230`, `python/worker.clj:1296–1309,1332–1343`, `python/host.clj:128–136`. |
| Timeout while connected | `TimeOutControl` ends the caller's wait without closing the channel. `CancelControlFuture` can stop a future that has not started, or signal an interrupt to a running future. The writer still completes or fails its queued write. The promise wait can fail on interrupt and run `finally`. A late acknowledgement can settle the old promise; it does not change the result the caller already saw. See `python/worker.clj:1287–1320`, `python/worker_peer.clj:62–79,132–162`, `session/cancellation.clj:65–104`. |

## Finding: an acknowledged Task cancel can miss an earlier callback

`HostCallRPC.adversarial.cfg` checks `NoMissedQueuedCallback` on the **current** protocol. The property says that a
successful cancel exchange must not leave a still-waiting target callback out of the reply claim when the host pump
already submitted that callback before the snapshot. The checker gives this trace:

1. Assign the peer session. The target registers callback 1 and sends its request (`Worker.java:119–132,280–287`).
2. The host pump submits its handler. The handler has not inserted 1 in `:serving`
   (`python/worker_peer.clj:177–186`; `python/worker.clj:248`).
3. The cancel thread takes a snapshot of `:serving`. It does not see 1. It sends `interrupt` for the target invocation
   (`python/worker.clj:1296–1305`).
4. The worker injects the exception and sends a positive acknowledgement. A positive acknowledgement reports that
   the interpreter accepted the exception, not that the thread saw it (`Worker.java:181–189,225–230`;
   `native/vispython/vispython.c:3123–3136`).
5. The host receives the acknowledgement. Its `finally` can only claim IDs in the snapshot. The caller observes
   a positive result, but callback 1 still waits.
   If its handler enters `:serving` between the snapshot and the claim, the same filter still skips it
   (`python/worker.clj:1298–1309,261–269`).

The guest uses `waiting.join()` for the callback. Native code checks for the Python exception only after the upcall
returns (`Worker.java:280–295`; `native/vispython/vispython.c:1480–1485`). The normal reply or peer loss can still
release the wait. The code does not require either to occur just because this cancel received a positive reply.
`python/worker.clj:1332–1343` retries a negative acknowledgement while the call is active, not a positive one.
This path is used by Task cancel (`task.clj:375–394`; `python/extensions.clj:2354–2358`). Block Stop uses
`:interrupt` and does not take this snapshot (`python/env.clj:1787–1807`).

**PROPOSAL:** Use the same synchronization point for pump submission and cancel selection, with a record that says
whether the callback precedes the cancel. A selected callback can receive a reply even if its handler has not yet
started. Keep callbacks that start during cleanup out of this claim. Define if the runtime must also cover requests
that have not reached the host pump. This proposal is not implemented or verified here.

## Bounds and assumptions

- One `WorkerIdentity`, one connected peer at a time, and at most two transport epochs. The replacement uses fresh
  maps and can reuse ID 1. Old work can still fail on the old peer. An old callback reply stays on its old peer;
  the model records a drop, not a late packet on the new socket. WorkerLifecycle owns replacement and shutdown.
- Two `SessionId` values: one assigned and one not assigned on this peer. An ordinary callback can claim the
  other session in its payload, but lookup uses the admitted caller. The model covers the trusted-thread door
  gate, not the finer policy of each door. Revocation can happen after authorization. There is no effect fence.
- Two `InvocationId` values: target and other. Call IDs are unique (`task.clj:34`). The `cancel` profile has three
  callback IDs: target, other, and cleanup. Cleanup follows exception injection and release of its earlier callback.
  The `multi` profile uses IDs 1 and 3 for two simultaneous callbacks of the same invocation, as in a native
  batch (`vispython.c:514,1656,3075–3129`). Other profiles have one callback per epoch. One ordinary host request
  uses the same numeric ID in the other direction. The `retry` profile allows one retry; each other cancel profile
  has one attempt. `timeout` allows a deadline at any point in that attempt, including while its write is in the
  queue or while its cancel replies are being sent. Profiles are separate initial cases, not a full combination.
- The socket model treats each line as whole. After loss, each pump can read buffered lines before its own drain
  or stop on a read fault. The model does not check partial lines, stream half-close, or registration after the
  guest's final drain and exit. It samples host EOF removal and promise delivery in one step, not one action per
  promise. Reads and writes carry no wall-clock durations. The model uses a bounded replacement hand-off after
  both EOF observations and host executor shutdown. It does not assert that process replacement waits for these
  observations in production. BlockExecution owns retirement; the timeout does not imply immediate retirement.
- A reply claim does not roll back an effect. The normal handler can run after a cancel claim, and the reply can
  be lost after the effect. There is no exactly-once effect promise or automatic effect retry. ExtensionReload owns
  how long a real reply keeps a context lease. Local caller cancel does not settle the real transport wait.
- Liveness is conditional. Weak fairness requires the modeled writer and pumps to progress when their steps stay
  enabled. The nested guest handler is assumed to return on a live connection. The EOF liveness property starts
  after transport loss and assumes each endpoint's pump observes it. The selected reply liveness check covers the
  `cancel` profile, where writes either progress or fail as the transport closes; it does not cover a write fault
  followed by a live, unresponsive peer. There is no fairness on loss, admission, initial callback dispatch or
  effects. `Pause` represents a live peer that waits. The inline pump mutant fails on a liveness cycle, not on a
  disabled deadlock check.

## Check results

Everystate 0.4.8, one search worker. The default configuration ran to completion. The failed checks stopped at a
counterexample; their counts are search counts at the failure, not the size of the full graph.

| Configuration or mutant | Verdict | Distinct | Generated | Depth | Time (ms) |
|---|---|---:|---:|---:|---:|
| `HostCallRPC.cfg` | **PASSED**, exhaustive | 947,651 | 4,209,133 | 56 | 13,451.8 |
| `HostCallRPC.adversarial.cfg` | **FAILED**: `NoMissedQueuedCallback`, 18 steps | 19,125 | 67,076 | 19 | 152.6 |
| `no_snapshot` | **FAILED**: `NoCleanupClaim`, 29 steps | 8,417 | 36,527 | 30 | 96.5 |
| `no_invocation` | **FAILED**: `CancelOnlyTarget`, 18 steps | 2,071 | 8,390 | 19 | 26.0 |
| `no_claim` | **FAILED**: `OneReplyWinner`, 21 steps | 3,190 | 13,875 | 22 | 40.8 |
| `no_admission` | **FAILED**: `DispatchUsesAuthority`, 7 steps | 8 | 15 | 8 | 2.0 |
| `no_thread_door` | **FAILED**: `ThreadDoorUsesAllowlist`, 7 steps | 8 | 15 | 8 | 2.0 |
| `no_epoch` | **FAILED**: `NoStaleSettlement`, 14 steps | 4,134 | 13,833 | 15 | 27.9 |
| `no_direction` | **FAILED**: `ReplyUsesDirection`, 6 steps | 209 | 461 | 7 | 3.0 |
| `inline_pump` | **FAILED**: `NestedSettles`, 13 steps then a wait cycle | 14 | 29 | 14 | 2.0 |

With no snapshot, cleanup enters `:serving` before the cancel claim and loses its own reply. With no invocation
filter, an unrelated callback in the snapshot receives a cancel error. With no normal claim guard, cancel claims
callback 1 and the normal handler claims it again. With no admission check, an unassigned caller can dispatch.
With no trusted-thread door gate, a blank caller uses the payload for a door outside the allowlist. With no epoch
check, an old reply settles the replacement callback while that callback waits. With no direction check, an inbound
request with ID 1 settles outbound work with ID 1. With inline serving, the host pump waits on the handler while the
reply that can release the handler waits on that same pump.


### Interleaving witnesses

Each check below fails on its named invariant, which is the negation of the state to reach. These are expected
counterexamples on the baseline, not additional defects.

| Invariant | State reached | Distinct | Generated | Depth | Time (ms) |
|---|---|---:|---:|---:|---:|
| `NoRetryWitness` | A false acknowledgement leads to a second attempt that receives a positive result. | 27,770 | 106,878 | 32 | 173.4 |
| `NoConnectedTimeoutWitness` | The caller times out while the interrupt is still queued and the channel stays open. | 154 | 390 | 8 | 2.8 |
| `NoLateAckWitness` | A positive acknowledgement arrives after timeout and after the control wait fails on interrupt. | 4,697 | 15,903 | 17 | 28.8 |
| `NoSerialBatchWitness` | Two matched callbacks are claimed; the second is interrupted only after the first write. | 202,759 | 831,818 | 29 | 1,434.0 |
| `NoHostDrainFirstWitness` | The host drains while a guest callback still waits. | 59 | 105 | 5 | 2.2 |
| `NoGuestDrainFirstWitness` | The guest drains while host work still waits. | 73 | 142 | 5 | 2.1 |

### Run the checks

Run this from `~/vis-everystate`. The mutant modules import the baseline module. Add the baseline directory to the
module search path when you check them. Each mutant disables one guard; the three cancel mutants also limit the
search to a connected peer. The witness checks negate reachability, so their expected result is a counterexample.

```sh
PYTHONPATH=src .venv/bin/python - <<'PY'
from pathlib import Path
from everystate import check

root = Path.home() / "vis/specs/tla/runtime"
base = root / "HostCallRPC.tla"
adversarial = root / "HostCallRPC.adversarial.cfg"

def run(label, spec, cfg):
    v = check(spec, config=cfg, module_dirs=[root], workers=1)
    print(label, v.status, v.property, v.distinct, v.generated, v.depth, round(v.duration_ms, 1))

run("baseline", base, base.with_suffix(".cfg"))
run("adversarial", base, adversarial)
for spec in sorted((root / "mutants").glob("HostCallRPC_*.tla")):
    run(spec.stem, spec, spec.with_suffix(".cfg"))

setup = adversarial.read_text().split("  Profiles", 1)[0]
for name, profile in {
    "NoRetryWitness": "retry",
    "NoConnectedTimeoutWitness": "timeout",
    "NoLateAckWitness": "timeout",
    "NoSerialBatchWitness": "multi",
    "NoHostDrainFirstWitness": "disconnect",
    "NoGuestDrainFirstWitness": "disconnect",
}.items():
    cfg = setup + f'  Profiles = {{"{profile}"}}\nINVARIANT TypeOK\nINVARIANT {name}\n'
    run(name, base, cfg)
PY
```

The finding was checked against the source. No application or native runtime tests were run for this model.
