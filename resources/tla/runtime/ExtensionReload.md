# ExtensionReload

The current code checks the session key and the snapshot before it reserves a context build. The reservation keeps the snapshot until the build completes. Publication checks the disposal mark and installs the row under the disposal lock. Close marks the session key before it stops its trusted worker. A call that already captured that key cannot start a build or register another request after the mark.

## Code map

Paths are relative to `src/com/blockether/vis/internal/`.

| Model step | Code |
|---|---|
| `UseCache`, `ClaimBuild` | `python/extensions.clj:2135–2142,2172–2185`. The context lock orders the key check and the snapshot directory check with collection. |
| `Collect`, `ReleaseScan` | `python/extensions.clj:1782–1785,1793–1802,5137–5143`. Scans, loaded entries, context references and build reservations keep their roots. |
| `OpenBuild`, `PublishBuild`, `DropBuild` | `python/extensions.clj:2144–2160,2193–2203`. The build runs outside the context lock. Publication refuses a marked build or disposed context. The caller drops its reservation in `finally`. |
| `MarkClosing`, worker stop, and row discard | `python/extensions.clj:4771–4796`; `python/worker.clj:348–368`. The close mark stays with the old session key. |
| `MarkDisposed` | `python/env.clj:1575–1578,1606–1620`; `python/extensions.clj:2154–2156`. Disposal marks the key before teardown. Its mark and the final check and row update use the same lock. |
| `SelectPeer`, `RegisterPeerCall` | `python/worker.clj:370–379,1252–1275`; `python/worker_peer.clj:147–156`. Selection checks admission. A selected peer also checks the mark when it registers the promise. |
| `ReadCandidate` | `python/extensions.clj:4873–4897`. A manifest hit needs its file and matching inputs. |

## Scope and bounds

One extension context key. The small configuration uses two reload flights and one caller. The adversarial configuration uses one reload flight and two callers. This keeps both overlapping publication and concurrent caller checks finite without requiring their full combination. The small and adversarial checks are safety checks. A separate cleanup profile checks progress under weak fairness. Guest replies or context builds can wait indefinitely. The model does not cover all scopes, worker keys, filesystem errors, or all forms of eviction.

A caller can capture registration before it reserves a build. If the root is already gone, the reservation fails. If the reservation exists first, collection leaves its root. `NoClosedSessionContext` checks publication after close. `NoClosedReservation` separately tests the reservation guard: a missing reservation guard must fail even if the worker-open guard prevents later publication. `NoLateWorkerAdmission` checks selection and build-open and promise registration, including the case where a call has already selected a peer. An old peer drains only its own replies. `NoDisposedContextUse` checks whether a cache hit, new reservation, or publication admission accepts an already disposed key. `NoPublicationAfterDisposalMark` checks that an admitted build cannot install its row after the mark. `HostCallRPC` owns transport settlement. `WorkerLifecycle` owns process termination.

## Results

The small, adversarial, cleanup and disposal-race configurations pass exhaustively. Each mutant disables one guard.

`ExtensionReload.disposal-race.cfg` checks the order of publication and the disposal mark. Without the disposal lock in publication, disposal can mark the key after `AdmitPublication` but before `PublishBuild`. `DisposalWithoutPublicationLock` finds this race. The existing row can stay until teardown if publication wins; `ExtensionReload.cleanup.cfg` checks `DisposedRowsClear` under weak fairness.

| Mutant | Failed property |
|---|---|
| `CollectLeasedSnapshot` | `LeaseKeepsContext` |
| `CollectReservedSnapshot` | `LiveContextHasSnapshot` |
| `DisposalWithoutPublicationLock` | `NoPublicationAfterDisposalMark` |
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
