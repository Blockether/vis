# Extension reload

## Scope

This model describes the current code at `4b5200dc7`. Code references without a path are to
`src/com/blockether/vis/internal/python/extensions.clj`. There is one scope, one global extension,
one session, one trusted session worker, one initial registration, at most two new scope flights,
at most two callers with one call each, one session build at a time, and at most three frozen roots.
The session worker has two generation labels: before and after the explicit session stop.
A frozen root is identified by its generation. The model does not distinguish two namespaces
built from the same root. An old call can keep its own context and snapshot after the cache changes.

Both checked-in configs use `Scenario = "today"`. They have the same transitions and check one
known race each so that the shorter counterexample does not hide the other. The bounded controls
check the other promises on today's code. An inline `proposal` profile adds fences. It is not a
pass for today's code.

## Fidelity changes

| Review gap | Code and model changes |
|---|---|
| Catalog and report order | `EnterPublication` checks flight identity while the load gate is held (5788–5799). `ReadCandidate`, `EditRegistry`, `SaveManifest`, `EditLoaded`, and `NotifyCatalog` separate saved-manifest lookup, global registry change, best-effort manifest write, loader entry change and notification (4836–4878, 4977–5004, 5255–5263, 5327–5427). Another caller can read the old loader entry after the new registry entry is visible. `MarkStale` sees realizations present at that point. `RetireRegistration` drops the old reference and can delete its root under the context lock. `CheckStaleWorker` tries idle retirement. `UnlockPublication`, `ReleaseScan` and `Report` separate unlocking, scan cleanup and result delivery (5428–5447, 5503–5513, 5799, 5843–5847). A flight already through the check can publish even if it reports `superseded`. The successor waits for delivery, not only unlock. |
| Call, build and teardown order | `CheckSandbox` and `Select` now split the worker liveness read from the loader entry read (2261–2284). `ClaimBuild`, `OpenBuild`, `PinBuild`, `EvaluateBuild` and `PublishBuild` split reservation, worker namespace open, snapshot pin, evaluation and cache install (629–646, 1983–2008, 2130–2182). `Acquire` counts a lease before `ResolveWorkerKey` reads the mapping and `SelectPeer` takes the worker key lock (120, 176–183, 2327–2358; `worker.clj:1143–1167,1198–1221`). `RegisterPeerCall` adds a pending promise to the captured peer; flush, send failure, reply, and EOF can follow separately (`worker_peer.clj:50–79,139–152,187–200`). `MarkClosing` flags only existing reservations; `RequestWorkerStop` removes the worker slot; `SettleStoppedPeer` settles pending replies; `CloseWorkerSocket` closes the channel; `DrainOldEOF` can run before or after stop returns and drains only peer 1; `FinishWorkerStop` releases the worker lock; `DiscardSessionRows` forgets cached contexts (4725–4744; `worker.clj:889–926,1366–1377`). A reply can settle before teardown finishes; settlement alone does not clear a lease. Forgetting a context row does not settle a pending RPC. Host context-lock steps wait for teardown; transport steps do not. |
| Deferred manifest match and refusal | A manifest hit is available only if a saved manifest exists and the plan allows an input match (4836–4851, 5255–5263). `StartDeferred` holds a shared context lease. `ResolveDeferred` compares live and saved registration. `ClearMatchedOpener` removes the pending opener before `RunDeferred`. On mismatch, `ClearPendingOpener` removes the pending opener, `InvalidateManifest` deletes the saved file, and `RefuseDeferred` discards the context and refuses the operation (136–147, 1963–1981, 4936–4937). `UseMismatchedDeferred` shows that bypassing the match can invoke a refused operation. `ReadAbsentManifest` shows that the next flight can reuse the deleted manifest only if the presence check is removed. |
| Last-good check | `EditRegistry` records an eligible previous row. `EditLoaded` checks the keep and retract choices against the recorded fallback for a failed replacement whose path moved. Same-path failure does not enter the removal branch. Reconciliation checks the selected row against the earlier fallback (5202–5210, 5367–5402). `DropLastGood` retracts an eligible old version when the keep guard is removed. |

A non-forced request joins the current flight; local cancellation of a wait does not stop that
flight (5719–5736, 5813–5858). The model leaves out steps that change only the joiner's progress
report. A busy old realization can answer a compatible call after reload (2121–2128); new leases
still check the resolved context under its lock (1812–1822, 2327–2344). The model collapses a
bounded resolution retry into refusal. Release after local cancellation waits for the real reply
(1824–1843, 2357–2366). The model does not simulate extra wait for replies of other calls.

## Findings in today's code

### Reload deletes a frozen import root that a caller still needs

Default trace: flight 2 enters publication and selects eager evaluation. The caller captures
registration 1 after the registry edit but before the loader entry update. The flight updates
`loaded`, notifies the catalog, marks stale workers, and retires registration 1. Retirement
can delete its root. The caller then claims a build from its captured entry.

The `opening-witness` profile keeps the root present at claim and at the start of open so that
the shorter trace cannot mask this second order: `Select(c1) → EditLoaded → NotifyCatalog →
MarkStale → ClaimBuild(c1) → OpenBuild → RetireRegistration`. The namespace open can block
before the lifecycle pin (629–646, 1988–1992). `context-builds` is not a root for either deletion
check (1805–1809, 5091–5101). The old entry text cannot supply an imported sibling module
(1877–1914). An uncached import can fail. The witness restricts the schedule; it is not a fix.

### A caller can publish a trusted context after session close

`CheckSandbox → Select → MarkClosing → RequestWorkerStop → SettleStoppedPeer →
CloseWorkerSocket → FinishWorkerStop → DiscardSessionRows → ClaimBuild → OpenBuild →
PinBuild → EvaluateBuild → PublishBuild`.

An asynchronous operation hook can keep a session environment (2779–2805) and pass the sandbox
worker liveness check (2261–2262). Disposal marks the sandbox context disposed and calls
extension teardown (`env.clj:1592–1607`). Teardown marks only current reservations
(4721–4733). The paused caller later claims a fresh reservation (2157–2164). Stopping the
trusted worker does not retire its key; an RPC can start a new process for that key
(`worker.clj:1143–1167,1198–1221,1366–1377`). `install-built-context!` checks only the build's
`:closed?` flag and publishes the row (2130–2146). This differs from a build already reserved
when close marks it; the `PublishClosedBuild` mutant checks that existing guard. The trace
shows a cleanup error, not access to unauthorized data.

Both findings were confirmed in the source. Neither is a recorded execution of the service.

### A leased call can register at the stop boundary

The worker-only baseline uses no reload flights. The call acquires its lease under
`session-contexts` and executes outside that lock (2327–2358). `run-in` reads the trusted key
(120,176–183). `worker.clj:1198–1221` takes the peer returned by `live` and passes it to
`worker_peer.clj:139–152`; registering the promise does not reread the worker slot.

- **Old peer:** `ResolveWorkerKey → SelectPeer(1) → MarkClosing → RequestWorkerStop →
  SettleStoppedPeer → RegisterPeerCall(1)`. A separate witness inserts `CloseWorkerSocket →
  DrainOldEOF` before registration. A late registration is possible even if the request send
  then throws and removes the promise (worker_peer.clj:147–152). This is not a successful
  post-close operation or proof of a stuck request.
- **Fresh worker:** `ResolveWorkerKey → MarkClosing → RequestWorkerStop → SettleStoppedPeer →
  CloseWorkerSocket → FinishWorkerStop → SelectPeer(2) → RegisterPeerCall(2)`, before
  `DiscardSessionRows`. `FinishWorkerStop` releases the worker key lock while teardown still
  holds the context lock (4725–4744; worker.clj:1366–1377). `live` can start another worker for
  the same key. The slice confirms fresh RPC admission; it does not assert that a callable
  exists on the fresh worker, that guest code runs, or that the process escapes later cleanup.
- **Peer isolation witness:** Delay old EOF until the fresh promise is pending. The old drain
  affects only generation 1. This is a reachability witness, not a third admission defect.

Numbers in parentheses identify the captured generation, not action parameters. These are
source-confirmed model schedules. No production trace shows a guest effect from them.

## PROPOSAL (not current code)

Under the context lock, refuse a build reservation if the session has closed or the selected
snapshot is gone. Keep a snapshot reference from reservation until evaluation ends and the
build publishes or drops its row. In `proposal` this checks only cached-row and frozen-root
ownership. It does not add a worker-admission fence.

The separate `admission-proposal` profile adds that fence. The check and the action share an
admission boundary with close marking: reject new worker selection or build-open and reject
pending registration after marking, even when the caller already selected the old peer. The
fence does not revoke a promise registered before marking. Do not implement this model as a
single lock held while waiting for an RPC reply. `RemoveWorkerAdmissionFence` bypasses the
fence and restores fresh registration before row discard.

## Check results

Run with `vis_everystate.check(path, config=..., workers=2, diagram=False)` from the
`vis-everystate` checkout. Each failure row lists the states explored before the first failure,
not the size of the full graph. Times are checker times from one run. Steps exclude `Init`.

| Configuration or mutant | Flights / callers | Verdict | Steps | Distinct / generated | Depth | Time |
|---|---:|---|---:|---:|---:|---:|
| Default | 2 / 2 | FAIL: `LiveContextHasSnapshot` | 14 | 40,683 / 134,068 | 15 | 156.3 ms |
| Adversarial | 2 / 2 | FAIL: `NoClosedSessionContext` | 13 | 40,293 / 132,773 | 14 | 144.6 ms |
| `opening-witness` | 2 / 1 | FAIL: `OpeningKeepsSnapshot` | 15 | 16,611 / 44,861 | 16 | 64.6 ms |
| Today control | 2 / 1 | PASS | — | 7,623,004 / 28,533,390 | 63 | 30,289.2 ms |
| Today control | 1 / 2 | PASS | — | 6,755,568 / 29,117,127 | 55 | 26,011.3 ms |
| Proposal safety | 2 / 1 | PASS | — | 6,913,095 / 25,866,634 | 62 | 30,533.2 ms |
| Proposal safety | 1 / 2 | PASS | — | 5,048,822 / 21,026,072 | 55 | 20,851.0 ms |
| Proposal safety and fair progress | 2 / 1 | PASS | — | 6,913,095 / 25,866,634 | 62 | 104,842.8 ms |
| Today: old peer after stop drain | 0 / 1 | FAIL: `NoLateOldRegistration` | 14 | 191 / 358 | 15 | 5.2 ms |
| Today: old peer after EOF | 0 / 1 | FAIL: `NoRegistrationAfterOldEOF` | 16 | 242 / 451 | 17 | 4.6 ms |
| Today: fresh peer before row discard | 0 / 1 | FAIL: `NoFreshRegistrationBeforeDiscard` | 16 | 258 / 474 | 17 | 4.5 ms |
| Today: fresh pending at old EOF (witness) | 0 / 1 | FAIL: `NoFreshPendingAtOldEOF` | 17 | 287 / 535 | 18 | 4.6 ms |
| Worker-admission proposal | 0 / 1 | PASS | — | 149 / 279 | 19 | 4.4 ms |
| `SupersededPublication` | 2 / 1 | FAIL: `OnlyEntitledPublication` | 5 | 87 / 147 | 6 | 5.5 ms |
| `ReleaseOnCancel` | 1 / 1 | FAIL: `ReplyKeepsLease` | 14 | 4,859 / 13,169 | 15 | 26.5 ms |
| `PublishClosedBuild` | 1 / 1 | FAIL: `NoClosedSessionContext` | 13 | 3,646 / 9,686 | 14 | 21.0 ms |
| `RetireBusyWorker` | 1 / 1 | FAIL: `StopsOnlyIdleWorker` | 20 | 16,692 / 46,785 | 21 | 60.1 ms |
| `CollectLeasedSnapshot` | 2 / 2 | FAIL: `LeaseKeepsContext` | 26 | 1,677,684 / 5,973,373 | 27 | 6,638.8 ms |
| `DropLastGood` | 1 / 1 | FAIL: `FailureRetainsLastGood` | 8 | 450 / 982 | 9 | 5.2 ms |
| `UseMismatchedDeferred` | 1 / 1 | FAIL: `DeferredCallMatches` | 9 | 632 / 1,458 | 10 | 6.2 ms |
| `ReadAbsentManifest` | 2 / 1 | FAIL: `ManifestHitNeedsFile` | 24 | 180,125 / 532,228 | 25 | 628.0 ms |
| `RemoveWorkerAdmissionFence` | 0 / 1 | FAIL: `NoFreshRegistrationBeforeDiscard` | 16 | 243 / 434 | 17 | 4.8 ms |

To reproduce the inline profiles, start with the default config:

- **Opening witness:** set one caller, set `Scenario = "opening-witness"`, and replace
  `INVARIANT LiveContextHasSnapshot` with `INVARIANT OpeningKeepsSnapshot`.
- **Today control:** remove `INVARIANT LiveContextHasSnapshot`. Keep `Scenario = "today"` and
  use the bounds in the table. Neither known race invariant is checked in this control.
- **Proposal safety:** add `INVARIANT NoClosedSessionContext`, set `Scenario = "proposal"`,
  and use the bounds in the table. Both race invariants are checked.
- **Proposal fair:** use the proposal safety config with two flights and one caller. Replace
  `INIT Init` and `NEXT Next` with `SPECIFICATION Spec`. Add `PROPERTY FlightReports` and
  `PROPERTY IdleStaleWorkerDrains` on separate lines.

- **Worker-only baseline:** set zero flights, one caller, and `Scenario = "admission-today"`.
  Append one invariant per check: `NoLateOldRegistration`, `NoRegistrationAfterOldEOF`,
  `NoFreshRegistrationBeforeDiscard`, or `NoFreshPendingAtOldEOF`. The last is deliberately
  negated to witness the overlap.
- **Worker-admission proposal:** set zero flights, one caller, and `Scenario = "admission-proposal"`.
  Add `INVARIANT NoClosedSessionContext` and `INVARIANT NoLateWorkerAdmission` to the default config.

The original eight mutants use the row and root proposal to keep baseline races from masking
their faults. The new mutant uses the worker-admission proposal and checks the narrower fresh
registration invariant to get the full trace. Each mutant disables one guard. No mutant fails
on a parse error or deadlock.

## Assumptions and limits

- Source admission is an input. Managed package installation checks `--trust` before admitting
  the package (`extension_package.py:945–949,1284–1290`; `extensions.clj:3901–3930`). Directory
  discovery also accepts configured or local files (3724–3790); it is not the package install
  check. Setting the worker role to trusted (639–640, 1969–1970) is not source approval.
- A manifest hit represents a verified input match. File data, permissions, copy and digest
  calculation are not modeled. A mismatch path assumes stale-file deletion succeeds. A write
  can fail without blocking the registration. The model does not model manifest path aliases.
- `HostCallRPC` owns transport promise resolution; `WorkerLifecycle` owns process termination
  and restarted process identity. `SettleReply` abstracts a reply or an unexpected loss for
  the captured peer. Stop and EOF each drain the old peer only; send failure handles a late
  write to that closed peer. The model groups promise delivery in each drain. It does not
  model all secondary stop attempts during cleanup (4739–4744,1804), or whether a fresh
  worker stays alive. Idle reload restarts reuse the old label when there is no retained
  peer. Calls that resolve the key after its context mapping disappears use the shared-key
  fallback in the code; the model does not follow that route.
- The fair profile assumes a flight with a continuously enabled next step advances. It also
  assumes an enabled stale-worker retirement attempt and started close sequence advance. No
  fairness forces guest replies or session builds to finish. This is not a production progress
  guarantee. No engine test or production trace conformance was run.
- One deferred call per registration exercises the shared opener, not every shared-worker
  action. Recovery, queued hook ownership, callable mismatch, multiple registrations or scopes,
  filesystem failures in deletion and global lock order remain outside the check.
