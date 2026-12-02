# ExtensionReload

The current code checks the session key and the snapshot before it reserves a context build. The reservation keeps the snapshot until the build completes. Close marks the session key before it stops its trusted worker. A call that already captured that key cannot start a build or register another request after the mark.

## Code map

Paths are relative to `src/com/blockether/vis/internal/`.

| Model step | Code |
|---|---|
| `UseCache`, `ClaimBuild` | `python/extensions.clj:2135–2142,2170–2184`. The context lock orders the key check and the snapshot directory check with collection. |
| `Collect`, `ReleaseScan` | `python/extensions.clj:1782–1785,1793–1802,5108–5114`. Scans, loaded entries, context references and build reservations keep their roots. |
| `OpenBuild`, `PublishBuild`, `DropBuild` | `python/extensions.clj:2144–2159,2192–2200`. The build runs outside the context lock. Publication refuses a marked build or disposed context. The caller drops its reservation in `finally`. |
| `MarkClosing`, worker stop, and row discard | `python/extensions.clj:4742–4766`; `python/worker.clj:348–368`. The close mark stays with the old session key. |
| `MarkDisposed` | `python/env.clj:1601–1614`; `python/extensions.clj:2144–2184`. Disposal marks the key before extension teardown. Cache lookup, reservation and publication refuse a disposed key. |
| `SelectPeer`, `RegisterPeerCall` | `python/worker.clj:370–379,1252–1275`; `python/worker_peer.clj:147–156`. Selection checks admission. A selected peer also checks the mark when it registers the promise. |
| `ReadCandidate` | `python/extensions.clj:4844–4869`. A manifest hit needs its file and matching inputs. |

## Scope and bounds

One extension context key. The small configuration uses two reload flights and one caller. The adversarial configuration uses one reload flight and two callers. This keeps both overlapping publication and concurrent caller checks finite without requiring their full combination. The small and adversarial checks are safety checks. A separate cleanup profile checks progress under weak fairness. Guest replies or context builds can wait indefinitely. The model does not cover all scopes, worker keys, filesystem errors, or all forms of eviction.

A caller can capture registration before it reserves a build. If the root is already gone, the reservation fails. If the reservation exists first, collection leaves its root. `NoClosedSessionContext` checks publication after close. `NoClosedReservation` separately tests the reservation guard: a missing reservation guard must fail even if the worker-open guard prevents later publication. `NoLateWorkerAdmission` checks selection and build-open and promise registration, including the case where a call has already selected a peer. An old peer drains only its own replies. `NoDisposedContextUse` checks whether a cache hit, new reservation, or publication admission accepts an already disposed key. It does not assert that the disposal mark and the row update are atomic. `HostCallRPC` owns transport settlement. `WorkerLifecycle` owns process termination.

## Results

The small, adversarial and cleanup configurations pass exhaustively. Each mutant disables one guard.

### Baseline race: publication can follow the disposal mark

`AdmitPublication` takes the context lock and checks the open reservation and disposal mark (`python/extensions.clj:2147–2156`). `MarkDisposed` can then set the mark without that lock (`python/env.clj:1601–1614`). `PublishBuild` installs the row under the still-held lock (`python/extensions.clj:2157`). This is the expected `NoPublicationAfterDisposalMark` counterexample in `ExtensionReload.disposal-race.cfg`. It does not admit a build after observing disposal.

Teardown waits for the context lock, then closes admission and discards the row (`python/extensions.clj:4742–4766`). `ExtensionReload.cleanup.cfg` checks `DisposedPublicationClears` under weak fairness for publication, lock acquisition after disposal, and the remaining close steps. The counterexample does not show a row that survives teardown or a guest effect.

| Mutant | Failed property |
|---|---|
| `CollectLeasedSnapshot` | `LeaseKeepsContext` |
| `CollectReservedSnapshot` | `LiveContextHasSnapshot` |
| `DropLastGood` | `FailureRetainsLastGood` |
| `PublishClosedBuild` | `NoClosedSessionContext` |
| `ReadAbsentManifest` | `ManifestHitNeedsFile` |
| `ReleaseOnCancel` | `ReplyKeepsLease` |
| `OpenAfterClose` | `NoLateWorkerAdmission` |
| `SelectAfterClose` | `NoLateWorkerAdmission` |
| `RegisterAfterClose` | `NoLateWorkerAdmission` |
| `UseDisposedCache` | `NoDisposedContextUse` |
| `ReserveDisposed` | `NoDisposedContextUse` |
| `PublishDisposed` | `NoDisposedContextUse` |
| `ReserveClosedSession` | `NoClosedReservation` |
| `ReserveMissingSnapshot` | `LiveContextHasSnapshot` |
| `RetireBusyWorker` | `StopsOnlyIdleWorker` |
| `SupersededPublication` | `OnlyEntitledPublication` |
| `UseMismatchedDeferred` | `DeferredCallMatches` |

Run `bin/check-tla --only ExtensionReload` from the Vis root.

## Removed cases

`RemoveWorkerAdmissionFence` changed a proposal. `OpenAfterClose`, `SelectAfterClose`, and `RegisterAfterClose` check the separate admission guards in the current code.
