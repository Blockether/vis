---- MODULE ExtensionReload ----
EXTENDS Naturals, FiniteSets

\* ContextLease covers a guest reply even after local cancellation.
\* HostCallRPC settles a pending reply on a response or transport loss (1834-1843).
\* WorkerLifecycle makes teardown end the old trusted process (4771-4796).
CONSTANTS Reloads, Callers
VARIABLES flight, current, registration, held, snapshots, deferred, manifest, registry,
          closePhase, contextBuild, local, calls, workerStale, stoppedBusy, workerSlot, oldEOF, admission
vars == <<flight, current, registration, held, snapshots, deferred, manifest, registry,
          closePhase, contextBuild, local, calls, workerStale, stoppedBusy, workerSlot, oldEOF, admission>>

Requests == 2..(Reloads + 1)
Snapshots == 1..(Reloads + 1)
Ids == 0..(Reloads + 1)
FlightStates == {"idle", "wait", "prepare", "prepared", "entered", "candidate", "registry", "manifest-written", "applied", "notified", "marked", "retired", "restart-checked", "unlocked", "released", "reported"}
Plans == {"none", "fail", "fail-moved", "remove", "unchanged", "eager", "deferred"}
ReportKinds == {"none", "done", "superseded"}
DeferredPhases == {"none", "pending", "opening", "matched", "mismatch", "pending-cleared", "invalidated", "refused", "ready-to-call", "bad-call", "called"}
ClosePhases == {"open", "marked", "stopping", "settled", "socket-closed", "worker-stopped", "closed"}
ContextLockFree == closePhase \in {"open", "closed"} /\ contextBuild.stage # "admitted"
BuildStates == {"none", "reserved", "opening", "pinned", "built", "admitted"}
CallStates == {"idle", "checked", "selected", "building", "ready", "leased", "keyed", "bound", "registered", "running", "cancelled", "replied", "detached", "done"}
WorkerGenerations == {1, 2}
NoCall(stage) == [stage |-> stage, source |-> 0, peer |-> 0, forgotten |-> FALSE]
NoBuild == [stage |-> "none", source |-> 0, closed |-> FALSE]
HoldsCall(c) == calls[c].stage \in {"leased", "keyed", "bound", "registered", "running", "cancelled", "replied"}
HasLease(c) == HoldsCall(c) /\ ~calls[c].forgotten
OwesReply(c) == calls[c].stage \in {"registered", "running", "cancelled", "detached"}
Leased == \E c \in Callers : HasLease(c)
Busy == Leased \/ (\E c \in Callers : OwesReply(c)) \/ contextBuild.stage # "none"
GatePhases == {"entered", "candidate", "registry", "manifest-written", "applied", "notified", "marked", "retired", "restart-checked"}
ClearGate == \A r \in Requests : flight[r].phase \notin GatePhases
ScanHolds(s) == IF s \in Requests
                THEN flight[s].phase \in ({"prepared", "unlocked"} \cup GatePhases)
                ELSE FALSE

Init ==
    /\ flight = [r \in Requests |-> [phase |-> "idle", plan |-> "none",
                  report |-> "none", allowed |-> TRUE, fallback |-> 0, selected |-> 0, manifestReadValid |-> TRUE]]
    /\ current = 1
    /\ registration = 1
    /\ held = 0
    /\ snapshots = {1}
    /\ deferred = [r \in Requests |-> "none"]
    /\ manifest = 1
    /\ registry = 1
    /\ closePhase = "open"
    /\ contextBuild = NoBuild
    /\ local = 0
    /\ calls = [c \in Callers |-> NoCall("idle")]
    /\ workerSlot = 0
    /\ oldEOF = FALSE
    /\ admission = [lateSelect |-> FALSE, lateRegister |-> FALSE, oldAfterDrain |-> FALSE,
                     oldAfterEOF |-> FALSE, freshCall |-> FALSE, freshBeforeDiscard |-> FALSE,
                     lateBuild |-> FALSE, freshPendingAtOldEOF |-> FALSE,
                     disposed |-> FALSE, admittedDisposed |-> FALSE, usedDisposed |-> FALSE, reservedDisposed |-> FALSE, publishedDisposed |-> FALSE]
    /\ workerStale = FALSE
    /\ stoppedBusy = FALSE

\* extensions.clj:1793-1802,5137-5143. A lease and a reservation each keep the root.
DeferredLease(s) == IF s \in Requests
                    THEN deferred[s] \in {"opening", "matched", "mismatch", "pending-cleared", "invalidated", "ready-to-call"}
                    ELSE FALSE
KeptByContext(s) ==
    \/ (\E c \in Callers : HasLease(c) /\ calls[c].source = s)
    \/ (contextBuild.stage \in {"pinned", "built", "admitted"} /\ contextBuild.source = s)
    \/ (contextBuild.stage \in {"reserved", "opening"} /\ contextBuild.source = s)
    \/ DeferredLease(s)

\* WorkerLifecycle owns process start and stop. This model names the
\* trusted generation before explicit session stop (1) and after it (2).
\* Ordinary idle reload restarts reuse label 1 while the key is open;
\* those restarts have no leased call that can retain their old peer.
PastStopDrain == {"settled", "socket-closed", "worker-stopped", "closed"}
WorkerKeyFree == closePhase \notin {"stopping", "settled", "socket-closed"}
KeyGeneration == IF workerSlot # 0 THEN workerSlot
                 ELSE IF closePhase \in {"open", "marked"} THEN 1 ELSE 2
\* worker.clj:348-379. Refuse selection, open and registration for the closed key.


\* extensions.clj:5826-5846. A forced request claims a successor. A join
\* reads the existing flight and does not change it (5732-5749,5826-5831).
Claim(r) ==
    /\ r = current + 1
    /\ current' = r
    /\ flight' = [flight EXCEPT ![r].phase = "wait"]
    /\ UNCHANGED <<registration, held, snapshots, deferred, manifest, registry, closePhase,
                    contextBuild, local, calls, workerStale, stoppedBusy, workerSlot, oldEOF, admission>>

\* extensions.clj:5783-5793. Wait for the predecessor, then check identity.
StartPrepare(r) ==
    /\ flight[r].phase = "wait"
    /\ \A p \in Requests : p < r => flight[p].phase = "reported"
    /\ r = current
    /\ flight' = [flight EXCEPT ![r].phase = "prepare"]
    /\ UNCHANGED <<current, registration, held, snapshots, deferred, manifest, registry, closePhase,
                    contextBuild, local, calls, workerStale, stoppedBusy, workerSlot, oldEOF, admission>>

\* extensions.clj:5132-5155,5179-5200,5225-5231. Plans are an input from
\* trusted discovery and preparation. A failed plan can include denied admission.
Prepare(r, p) ==
    /\ flight[r].phase = "prepare"
    /\ p \in Plans \ {"none"}
    /\ flight' = [flight EXCEPT ![r].phase = "prepared", ![r].plan = p]
    /\ snapshots' = IF p \in {"eager", "deferred"} THEN snapshots \cup {r} ELSE snapshots
    /\ UNCHANGED <<current, registration, held, deferred, manifest, registry, closePhase,
                    contextBuild, local, calls, workerStale, stoppedBusy, workerSlot, oldEOF, admission>>

\* extensions.clj:5800-5811. The check is under the load lock. A request
\* that claims the scope later does not take this right away.
EnterPublication(r) ==
    /\ flight[r].phase = "prepared"
    /\ ClearGate
    /\ r = current
    /\ flight' = [flight EXCEPT ![r].phase = "entered", ![r].allowed = (r = current)]
    /\ UNCHANGED <<current, registration, held, snapshots, deferred, manifest, registry, closePhase,
                    contextBuild, local, calls, workerStale, stoppedBusy, workerSlot, oldEOF, admission>>

\* extensions.clj:5268-5276,5343-5357,4853-4868. The manifest read
\* takes place under the load gate. A missing file or non-matching inputs
\* lead to eager evaluation. A hit is an input match, not a trust decision.
ReadCandidate(r, hit) ==
    LET p == flight[r].plan
    IN /\ flight[r].phase = "entered"
       /\ (hit => p = "deferred")
       /\ (hit => manifest # 0)
       /\ flight' = [flight EXCEPT ![r].phase = "candidate",
                     ![r].plan = IF p = "deferred" /\ ~hit THEN "eager" ELSE p,
                     ![r].manifestReadValid = (~hit \/ manifest # 0)]
       /\ UNCHANGED <<current, registration, held, snapshots, deferred, manifest, registry,
                       closePhase, contextBuild, local, calls, workerStale, stoppedBusy, workerSlot, oldEOF, admission>>

\* extensions.clj:4992-5006 for a global load; 5374-5415 for a
\* failure or removal. Record eligibility before the cleanup decision.
\* A failed replacement at a new path can retain the old package row.
EditRegistry(r) ==
    LET p == flight[r].plan
        selected == IF p \in {"eager", "deferred"} THEN r
                    ELSE IF p = "remove" THEN 0 ELSE registry
        fallback == IF p \in {"fail", "fail-moved"} THEN registration ELSE 0
    IN /\ flight[r].phase = "candidate"
       /\ registry' = selected
       /\ deferred' = IF p = "deferred" THEN [deferred EXCEPT ![r] = "pending"] ELSE deferred
       /\ flight' = [flight EXCEPT ![r].phase = "registry", ![r].fallback = fallback]
       /\ UNCHANGED <<current, registration, held, snapshots, manifest, closePhase,
                       contextBuild, local, calls, workerStale, stoppedBusy, workerSlot, oldEOF, admission>>

\* extensions.clj:4870-4895,5343-5373. A manifest write is best effort.
\* It runs after registry registration but before the loaded entry is swapped.
SaveManifest(r, wrote) ==
    /\ flight[r].phase = "registry"
    /\ (wrote => flight[r].plan = "eager")
    /\ manifest' = IF wrote THEN r ELSE manifest
    /\ flight' = [flight EXCEPT ![r].phase = "manifest-written"]
    /\ UNCHANGED <<current, registration, held, snapshots, deferred, registry,
                    closePhase, contextBuild, local, calls, workerStale, stoppedBusy, workerSlot, oldEOF, admission>>

\* extensions.clj:5361-5373,5405-5415. The global registry can already
\* show a replacement when loaded still points to the old registration.
\* Failure at the same path does not enter the removal branch at all.
EditLoaded(r, selected) ==
    LET p == flight[r].plan
        fallback == flight[r].fallback
    IN /\ flight[r].phase = "manifest-written"
       /\ selected \in (IF p = "fail-moved" THEN {0, registration} ELSE {registry})
       /\ (p # "fail-moved" \/ fallback = 0 \/ selected # 0)
       /\ registry' = selected
       /\ registration' = selected
       /\ held' = IF selected # registration THEN registration ELSE 0
       /\ flight' = [flight EXCEPT ![r].phase = "applied", ![r].selected = selected]
       /\ UNCHANGED <<current, snapshots, deferred, manifest, closePhase,
                       contextBuild, local, calls, workerStale, stoppedBusy, workerSlot, oldEOF, admission>>

\* extensions.clj:5421-5436. Cached session surfaces get the new catalog
\* before the old registration contexts are marked and retired.
NotifyCatalog(r) ==
    /\ flight[r].phase = "applied"
    /\ flight' = [flight EXCEPT ![r].phase = "notified"]
    /\ UNCHANGED <<current, registration, held, snapshots, deferred, manifest, registry,
                    closePhase, contextBuild, local, calls, workerStale, stoppedBusy, workerSlot, oldEOF, admission>>

\* extensions.clj:5441-5443,2075-2086. Mark the workers with a realization
\* of the retired source, not a future realization that has not published.
MarkStale(r) ==
    /\ flight[r].phase = "notified"
    /\ ContextLockFree
    /\ flight' = [flight EXCEPT ![r].phase = "marked"]
    /\ workerStale' = (workerStale \/ (held # 0 /\ local = held))
    /\ UNCHANGED <<current, registration, held, snapshots, deferred, manifest, registry,
                    closePhase, contextBuild, local, calls, stoppedBusy, workerSlot, oldEOF, admission>>

\* extensions.clj:5444-5450,4719-4731. With no queued hook, retire the
\* old registration under the context lock. An opening shared call keeps its lease.
RetireRegistration(r) ==
    /\ flight[r].phase = "marked"
    /\ ContextLockFree
    /\ flight' = [flight EXCEPT ![r].phase = "retired"]
    /\ held' = 0
    /\ snapshots' = IF held \notin {registry, registration, local} /\ ~ScanHolds(held) /\ ~KeptByContext(held)
                     THEN snapshots \ {held} ELSE snapshots
    /\ UNCHANGED <<current, registration, deferred, manifest, registry,
                    closePhase, contextBuild, local, calls, workerStale, stoppedBusy, workerSlot, oldEOF, admission>>

\* extensions.clj:5451-5454,2088-2133. Attempt idle retirement before
\* releasing the load lock. A busy worker remains stale for a later attempt.
CanRestart == workerStale /\ ~Busy
CheckStaleWorker(r) ==
    /\ flight[r].phase = "retired"
    /\ ContextLockFree
    /\ flight' = [flight EXCEPT ![r].phase = "restart-checked"]
    /\ local' = IF CanRestart THEN 0 ELSE local
    /\ workerSlot' = IF CanRestart THEN 0 ELSE workerSlot
    /\ workerStale' = IF CanRestart THEN FALSE ELSE workerStale
    /\ stoppedBusy' = (stoppedBusy \/ (CanRestart /\ Busy))
    /\ UNCHANGED <<current, registration, held, snapshots, deferred, manifest, registry,
                    closePhase, contextBuild, calls, oldEOF, admission>>

\* extensions.clj:5137-5143,5815-5844. The outer finally releases the scan roots.
UnlockPublication(r) ==
    /\ flight[r].phase = "restart-checked"
    /\ flight' = [flight EXCEPT ![r].phase = "unlocked"]
    /\ UNCHANGED <<current, registration, held, snapshots, deferred, manifest, registry,
                    closePhase, contextBuild, local, calls, workerStale, stoppedBusy, workerSlot, oldEOF, admission>>

ReleaseScan(r) ==
    /\ flight[r].phase = "unlocked" \/ (flight[r].phase = "prepared" /\ r # current)
    /\ ContextLockFree
    /\ flight' = [flight EXCEPT ![r].phase = "released"]
    /\ snapshots' = IF r \notin {registry, registration, held, local} /\ ~KeptByContext(r)
                     THEN snapshots \ {r} ELSE snapshots
    /\ UNCHANGED <<current, registration, held, deferred, manifest, registry,
                    closePhase, contextBuild, local, calls, workerStale, stoppedBusy, workerSlot, oldEOF, admission>>

\* extensions.clj:5853-5861. A flight can publish and still report
\* superseded. The successor cannot prepare until this delivery.
Report(r) ==
    /\ \/ flight[r].phase = "released"
       \/ /\ flight[r].phase = "wait"
          /\ r # current
          /\ \A p \in Requests : p < r => flight[p].phase = "reported"
    /\ flight' = [flight EXCEPT ![r].phase = "reported",
                  ![r].report = IF r = current THEN "done" ELSE "superseded"]
    /\ UNCHANGED <<current, registration, held, snapshots, deferred, manifest, registry,
                    closePhase, contextBuild, local, calls, workerStale, stoppedBusy, workerSlot, oldEOF, admission>>

\* extensions.clj:143-152,1982-2000,2029-2050,4944-4954. Deferred
\* publication uses the manifest read by ReadCandidate. The first
\* shared call holds a lease, then checks the result of live evaluation.
StartDeferred(r) ==
    /\ deferred[r] = "pending"
    /\ r \in {registry, registration, held}
    /\ ContextLockFree
    /\ deferred' = [deferred EXCEPT ![r] = "opening"]
    /\ UNCHANGED <<flight, current, registration, held, snapshots, manifest, registry,
                    closePhase, contextBuild, local, calls, workerStale, stoppedBusy, workerSlot, oldEOF, admission>>

ResolveDeferred(r, ok) ==
    /\ deferred[r] = "opening"
    /\ deferred' = [deferred EXCEPT ![r] = IF ok THEN "matched" ELSE "mismatch"]
    /\ UNCHANGED <<flight, current, registration, held, snapshots, manifest, registry,
                    closePhase, contextBuild, local, calls, workerStale, stoppedBusy, workerSlot, oldEOF, admission>>

\* extensions.clj:1996-2000,4953-4954. Remove the pending opener and
\* invalidate the saved file before discarding the context and refusing the call.
ClearPendingOpener(r) ==
    /\ deferred[r] = "mismatch"
    /\ deferred' = [deferred EXCEPT ![r] = "pending-cleared"]
    /\ UNCHANGED <<flight, current, registration, held, snapshots, manifest, registry,
                    closePhase, contextBuild, local, calls, workerStale, stoppedBusy, workerSlot, oldEOF, admission>>

InvalidateManifest(r) ==
    /\ deferred[r] = "pending-cleared"
    /\ manifest' = 0
    /\ deferred' = [deferred EXCEPT ![r] = "invalidated"]
    /\ UNCHANGED <<flight, current, registration, held, snapshots, registry,
                    closePhase, contextBuild, local, calls, workerStale, stoppedBusy, workerSlot, oldEOF, admission>>

RefuseDeferred(r) ==
    /\ deferred[r] = "invalidated"
    /\ ContextLockFree
    /\ deferred' = [deferred EXCEPT ![r] = "refused"]
    /\ UNCHANGED <<flight, current, registration, held, snapshots, manifest, registry,
                    closePhase, contextBuild, local, calls, workerStale, stoppedBusy, workerSlot, oldEOF, admission>>

\* extensions.clj:143-152. Remove the pending opener after a successful
\* evaluation before handing control back to the requested operation.
ClearMatchedOpener(r) ==
    /\ deferred[r] = "matched"
    /\ deferred' = [deferred EXCEPT ![r] = "ready-to-call"]
    /\ UNCHANGED <<flight, current, registration, held, snapshots, manifest, registry,
                    closePhase, contextBuild, local, calls, workerStale, stoppedBusy, workerSlot, oldEOF, admission>>

\* extensions.clj:143-154,1982-2000. Only a successful opener returns
\* to invoke the requested callable.
RunDeferred(r) ==
    /\ deferred[r] \in {"ready-to-call", "mismatch"}
    /\ deferred[r] = "ready-to-call"
    /\ deferred' = [deferred EXCEPT ![r] = IF deferred[r] = "ready-to-call" THEN "called" ELSE "bad-call"]
    /\ UNCHANGED <<flight, current, registration, held, snapshots, manifest, registry,
                    closePhase, contextBuild, local, calls, workerStale, stoppedBusy, workerSlot, oldEOF, admission>>

\* When a context drains or its cache row is replaced, the implementation
\* can discard it and try to collect the now-unreferenced root (1781-1809).
\* This step represents that cleanup, not collection of a referenced root.
Collect(s) ==
    /\ ContextLockFree
    /\ s \in snapshots
    /\ s \notin {registry, registration, held, local}
    /\ ~ScanHolds(s)
    /\ ~KeptByContext(s)
    /\ snapshots' = snapshots \ {s}
    /\ UNCHANGED <<flight, current, registration, held, deferred, manifest, registry,
                    closePhase, contextBuild, local, calls, workerStale, stoppedBusy, workerSlot, oldEOF, admission>>

\* extensions.clj:2265-2304. Check the sandbox and capture the source row
\* before taking session-contexts. All sites in this model remain compatible.
CheckSandbox(c) ==
    /\ calls[c].stage = "idle"
    /\ closePhase = "open"
    /\ calls' = [calls EXCEPT ![c].stage = "checked"]
    /\ UNCHANGED <<flight, current, registration, held, snapshots, deferred, manifest, registry,
                    closePhase, contextBuild, local, workerStale, stoppedBusy, workerSlot, oldEOF, admission>>

Select(c) ==
    /\ calls[c].stage = "checked"
    /\ registration # 0
    /\ calls' = [calls EXCEPT ![c] = [NoCall("selected") EXCEPT !.source = registration]]
    /\ UNCHANGED <<flight, current, registration, held, snapshots, deferred, manifest, registry,
                    closePhase, contextBuild, local, workerStale, stoppedBusy, workerSlot, oldEOF, admission>>

\* extensions.clj:2135-2142,2172-2189. A busy old realization can be used
\* again if the callable still matches. Other callers wait for a build.
Usable(c) == local # 0 /\ (local = calls[c].source \/
                          (\E k \in Callers : HasLease(k) /\ calls[k].source = local))
UseCache(c) ==
    /\ ContextLockFree
    /\ calls[c].stage = "selected"
    /\ closePhase = "open"
    /\ Usable(c)
    /\ ~admission.disposed
    /\ calls' = [calls EXCEPT ![c] = [NoCall("ready") EXCEPT !.source = local]]
    /\ admission' = [admission EXCEPT !.usedDisposed = (@ \/ admission.disposed)]
    /\ UNCHANGED <<flight, current, registration, held, snapshots, deferred, manifest, registry,
                    closePhase, contextBuild, local, workerStale, stoppedBusy, workerSlot, oldEOF>>

\* extensions.clj:2172-2185. Check the key and the snapshot before making a reservation.
ClaimBuild(c) ==
    /\ ContextLockFree
    /\ calls[c].stage = "selected"
    /\ ~Usable(c)
    /\ ~admission.disposed
    /\ contextBuild.stage = "none"
    /\ closePhase = "open"
    /\ calls[c].source \in snapshots
    /\ contextBuild' = [stage |-> "reserved",
                         source |-> calls[c].source, closed |-> FALSE]
    /\ calls' = [calls EXCEPT ![c].stage = "building"]
    /\ admission' = [admission EXCEPT !.reservedDisposed = (@ \/ admission.disposed)]
    /\ UNCHANGED <<flight, current, registration, held, snapshots, deferred, manifest, registry,
                    closePhase, local, workerStale, stoppedBusy, workerSlot, oldEOF>>

\* extensions.clj:2193-2196,2213-2226,2007. Namespace open can start a
\* trusted process and wait for worker RPCs before a lifecycle row exists.
OpenBuild ==
    /\ contextBuild.stage = "reserved"
    /\ WorkerKeyFree
    /\ closePhase = "open"
    /\ contextBuild' = [contextBuild EXCEPT !.stage = "opening"]
    /\ workerSlot' = KeyGeneration
    /\ admission' = [admission EXCEPT !.lateBuild = (@ \/ closePhase # "open")]
    /\ UNCHANGED <<flight, current, registration, held, snapshots, deferred, manifest, registry,
                    closePhase, local, calls, workerStale, stoppedBusy, oldEOF>>

\* A lifecycle reference takes over after the namespace opens.
PinBuild ==
    /\ contextBuild.stage = "opening"
    /\ contextBuild' = [contextBuild EXCEPT !.stage = "pinned"]
    /\ UNCHANGED <<flight, current, registration, held, snapshots, deferred, manifest, registry,
                    closePhase, local, calls, workerStale, stoppedBusy, workerSlot, oldEOF, admission>>

\* extensions.clj:2007-2027. Evaluation happens after the reference is
\* recorded. If the root is already gone, DropBuild models a failed import.
EvaluateBuild ==
    /\ contextBuild.stage = "pinned"
    /\ contextBuild.source \in snapshots
    /\ contextBuild' = [contextBuild EXCEPT !.stage = "built"]
    /\ UNCHANGED <<flight, current, registration, held, snapshots, deferred, manifest, registry,
                    closePhase, local, calls, workerStale, stoppedBusy, workerSlot, oldEOF, admission>>

\* extensions.clj:2144-2160,4775-4784. Close marks active reservations before stopping the worker.
AdmitPublication ==
    /\ ContextLockFree
    /\ contextBuild.stage = "built"
    /\ ~admission.disposed
    /\ ~contextBuild.closed
    /\ contextBuild' = [contextBuild EXCEPT !.stage = "admitted"]
    /\ admission' = [admission EXCEPT !.admittedDisposed = (@ \/ admission.disposed)]
    /\ UNCHANGED <<flight, current, registration, held, snapshots, deferred, manifest, registry,
                    closePhase, local, calls, workerStale, stoppedBusy, workerSlot, oldEOF>>

\* Publication holds both the context lock and the disposal lock.
PublishBuild ==
    /\ contextBuild.stage = "admitted"
    /\ contextBuild' = NoBuild
    /\ local' = contextBuild.source
    /\ calls' = [c \in Callers |-> IF calls[c].stage = "building"
                                   THEN [calls[c] EXCEPT !.stage = "ready"] ELSE calls[c]]
    /\ admission' = [admission EXCEPT !.publishedDisposed = (@ \/ admission.disposed)]
    /\ UNCHANGED <<flight, current, registration, held, snapshots, deferred, manifest, registry,
                    closePhase, workerStale, stoppedBusy, workerSlot, oldEOF>>

\* extensions.clj:2007-2027,2193-2203. Includes an ordinary build failure.
DropBuild ==
    /\ ContextLockFree
    /\ contextBuild.stage # "none"
    /\ contextBuild' = NoBuild
    /\ calls' = [c \in Callers |-> IF calls[c].stage = "building"
                                   THEN NoCall("done") ELSE calls[c]]
    /\ UNCHANGED <<flight, current, registration, held, snapshots, deferred, manifest, registry,
                    closePhase, local, workerStale, stoppedBusy, workerSlot, oldEOF, admission>>

\* extensions.clj:1831-1841,2346-2364. The lock protects the retire check
\* and increment, but not the earlier resolution. A lost target runs no code.
Acquire(c) ==
    /\ ContextLockFree
    /\ calls[c].stage = "ready"
    /\ calls[c].source = local
    /\ calls' = [calls EXCEPT ![c].stage = "leased"]
    /\ UNCHANGED <<flight, current, registration, held, snapshots, deferred, manifest, registry,
                    closePhase, contextBuild, local, workerStale, stoppedBusy, workerSlot, oldEOF, admission>>

\* extensions.clj:120-127,183-190,2350-2368. Acquire records the key under
\* the context lock. The admitted call uses this key even if the mapping is gone.
\* ResolveWorkerKey adds no new key choice. SelectPeer still checks admission.
ResolveWorkerKey(c) ==
    /\ calls[c].stage = "leased"
    /\ ~calls[c].forgotten
    /\ calls' = [calls EXCEPT ![c].stage = "keyed"]
    /\ UNCHANGED <<flight, current, registration, held, snapshots, deferred, manifest, registry,
                    closePhase, contextBuild, local, workerStale, stoppedBusy, workerSlot, oldEOF, admission>>

\* worker.clj:1244-1275,1305-1308.
\* live selects a worker under its key lock and can start a new one.
\* The peer returned by live remains the target even if the slot changes.
SelectPeer(c) ==
    /\ calls[c].stage = "keyed"
    /\ WorkerKeyFree
    /\ closePhase = "open"
    /\ workerSlot' = KeyGeneration
    /\ calls' = [calls EXCEPT ![c].stage = "bound", ![c].peer = KeyGeneration]
    /\ admission' = [admission EXCEPT !.lateSelect = (@ \/ closePhase # "open"),
                                     !.freshCall = (@ \/ KeyGeneration = 2)]
    /\ UNCHANGED <<flight, current, registration, held, snapshots, deferred, manifest, registry,
                    closePhase, contextBuild, local, workerStale, stoppedBusy, oldEOF>>

\* worker_peer.clj:139-152. Registration uses the captured peer, not the
\* current key slot. It can race both stop's drain and the pump's EOF drain.
RegisterPeerCall(c) ==
    /\ calls[c].stage = "bound"
    /\ closePhase = "open"
    /\ calls' = [calls EXCEPT ![c].stage = "registered"]
    /\ admission' = [admission EXCEPT !.lateRegister = (@ \/ closePhase # "open"),
                      !.oldAfterDrain = (@ \/ (calls[c].peer = 1 /\ closePhase \in PastStopDrain)),
                      !.oldAfterEOF = (@ \/ (calls[c].peer = 1 /\ oldEOF)),
                      !.freshBeforeDiscard = (@ \/ (calls[c].peer = 2 /\ closePhase = "worker-stopped"))]
    /\ UNCHANGED <<flight, current, registration, held, snapshots, deferred, manifest, registry,
                    closePhase, contextBuild, local, workerStale, stoppedBusy, workerSlot, oldEOF>>

\* worker_peer.clj:50-79,153-158. A send uses its bound peer; on a
\* closed channel it can fail without a guest receiving the request.
OldSocketClosed == closePhase \in {"socket-closed", "worker-stopped", "closed"}
FlushPeerCall(c) ==
    /\ calls[c].stage = "registered"
    /\ (calls[c].peer # 1 \/ ~OldSocketClosed)
    /\ calls' = [calls EXCEPT ![c].stage = "running"]
    /\ UNCHANGED <<flight, current, registration, held, snapshots, deferred, manifest, registry,
                    closePhase, contextBuild, local, workerStale, stoppedBusy, workerSlot, oldEOF, admission>>

FailPeerSend(c) ==
    /\ calls[c].stage = "registered"
    /\ calls[c].peer = 1
    /\ OldSocketClosed
    /\ calls' = [calls EXCEPT ![c].stage = "replied"]
    /\ UNCHANGED <<flight, current, registration, held, snapshots, deferred, manifest, registry,
                    closePhase, contextBuild, local, workerStale, stoppedBusy, workerSlot, oldEOF, admission>>

\* extensions.clj:2346-2358,2359-2364. Abstract the bounded retry after a
\* lost target as a refusal; cancellation before acquisition owns no lease.
RefuseOrWithdraw(c) ==
    /\ \/ calls[c].stage \in {"checked", "selected", "ready"}
       \/ /\ calls[c].stage \in {"leased", "keyed", "bound"}
          /\ (closePhase # "open" \/ (calls[c].stage = "leased" /\ calls[c].forgotten))
          /\ ContextLockFree
    /\ calls' = [calls EXCEPT ![c] = NoCall("done")]
    /\ UNCHANGED <<flight, current, registration, held, snapshots, deferred, manifest, registry,
                    closePhase, contextBuild, local, workerStale, stoppedBusy, workerSlot, oldEOF, admission>>

\* extensions.clj:1853-1862,2379-2387. The caller can stop waiting first.
CancelWaiter(c) ==
    /\ calls[c].stage = "running"
    /\ calls' = [calls EXCEPT ![c].stage = "cancelled"]
    /\ UNCHANGED <<flight, current, registration, held, snapshots, deferred, manifest, registry,
                    closePhase, contextBuild, local, workerStale, stoppedBusy, workerSlot, oldEOF, admission>>

\* extensions.clj:1853-1862. Reply or peer exit resolves the promise.
SettleReply(c) ==
    /\ calls[c].stage \in {"running", "cancelled", "detached"}
    /\ (calls[c].peer # 1 \/ ~oldEOF)
    /\ calls' = [calls EXCEPT ![c].stage = "replied"]
    /\ UNCHANGED <<flight, current, registration, held, snapshots, deferred, manifest, registry,
                    closePhase, contextBuild, local, workerStale, stoppedBusy, workerSlot, oldEOF, admission>>

\* extensions.clj:1843-1862. Do not release on local cancellation alone.
Release(c) ==
    /\ ContextLockFree
    /\ calls[c].stage \in {"replied", "cancelled"}
    /\ ~OwesReply(c)
    /\ calls' = [calls EXCEPT ![c] = IF OwesReply(c) THEN [@ EXCEPT !.stage = "detached"]
                                       ELSE NoCall("done")]
    /\ UNCHANGED <<flight, current, registration, held, snapshots, deferred, manifest, registry,
                    closePhase, contextBuild, local, workerStale, stoppedBusy, workerSlot, oldEOF, admission>>

\* extensions.clj:2088-2133,5544-5553. A stale trusted worker drains;
\* closing a session is a different action and stops its peer.
RetireStaleWorker ==
    /\ ContextLockFree
    /\ CanRestart
    /\ ClearGate
    /\ local' = 0
    /\ workerSlot' = 0
    /\ workerStale' = FALSE
    /\ stoppedBusy' = Busy
    /\ UNCHANGED <<flight, current, registration, held, snapshots, deferred, manifest, registry,
                    closePhase, contextBuild, calls, oldEOF, admission>>

\* extensions.clj:4771-4796. The host keeps the context lock throughout
\* teardown, but worker replies do not take that lock.
MarkClosing ==
    /\ closePhase = "open" /\ ContextLockFree
    /\ closePhase' = "marked"
    /\ contextBuild' = IF contextBuild.stage = "none" THEN NoBuild
                        ELSE [contextBuild EXCEPT !.closed = TRUE]
    /\ UNCHANGED <<flight, current, registration, held, snapshots, deferred, manifest, registry,
                    local, calls, workerStale, stoppedBusy, workerSlot, oldEOF, admission>>

\* worker.clj:1474-1485. Remove the stopped process from the worker slot.
RequestWorkerStop ==
    /\ closePhase = "marked"
    /\ closePhase' = "stopping"
    /\ workerSlot' = 0
    /\ UNCHANGED <<flight, current, registration, held, snapshots, deferred, manifest, registry,
                    contextBuild, local, calls, workerStale, stoppedBusy, oldEOF, admission>>

\* worker.clj:983-986. The stop drain takes only the promises present
\* then. Settlement does not release the counted leases.
SettleStoppedPeer ==
    /\ closePhase = "stopping"
    /\ closePhase' = "settled"
    /\ calls' = [c \in Callers |-> IF OwesReply(c) /\ calls[c].peer = 1
                                   THEN [calls[c] EXCEPT !.stage = "replied"] ELSE calls[c]]
    /\ UNCHANGED <<flight, current, registration, held, snapshots, deferred, manifest, registry,
                    contextBuild, local, workerStale, stoppedBusy, workerSlot, oldEOF, admission>>

\* worker.clj:984-998. Close the channel after settling existing replies.
CloseWorkerSocket ==
    /\ closePhase = "settled"
    /\ closePhase' = "socket-closed"
    /\ UNCHANGED <<flight, current, registration, held, snapshots, deferred, manifest, registry,
                    contextBuild, local, calls, workerStale, stoppedBusy, workerSlot, oldEOF, admission>>

\* worker_peer.clj:212-218. The pump drains only the old peer on EOF.
\* It need not run before worker stop returns or before rows are removed.
DrainOldEOF ==
    /\ OldSocketClosed
    /\ ~oldEOF
    /\ oldEOF' = TRUE
    /\ admission' = [admission EXCEPT !.freshPendingAtOldEOF =
                         (\E c \in Callers : OwesReply(c) /\ calls[c].peer = 2)]
    /\ calls' = [c \in Callers |-> IF OwesReply(c) /\ calls[c].peer = 1
                                   THEN [calls[c] EXCEPT !.stage = "replied"] ELSE calls[c]]
    /\ UNCHANGED <<flight, current, registration, held, snapshots, deferred, manifest, registry,
                    closePhase, contextBuild, local, workerStale, stoppedBusy, workerSlot>>

\* worker.clj:998-1014,1479-1485. Stop returns after the cleanup attempt.
\* It releases the worker lock, but not the context lock. The process can still run.
\* FinishWorkerStop tracks the return, not process exit, so it covers both orders.
FinishWorkerStop ==
    /\ closePhase = "socket-closed"
    /\ closePhase' = "worker-stopped"
    /\ UNCHANGED <<flight, current, registration, held, snapshots, deferred, manifest, registry,
                    contextBuild, local, calls, workerStale, stoppedBusy, workerSlot, oldEOF, admission>>

\* extensions.clj:4785-4795,1843-1851. Forget cached contexts only after
\* worker stop returns. Forgetting a lease does not settle a late RPC.
\* Late host release is a no-op on a forgotten row.
DiscardSessionRows ==
    /\ closePhase = "worker-stopped"
    /\ closePhase' = "closed"
    /\ local' = 0
    /\ calls' = [c \in Callers |-> IF HasLease(c) /\ calls[c].source = local
                                   THEN [calls[c] EXCEPT !.forgotten = TRUE] ELSE calls[c]]
    /\ UNCHANGED <<flight, current, registration, held, snapshots, deferred, manifest, registry,
                    contextBuild, workerStale, stoppedBusy, workerSlot, oldEOF, admission>>

FlightStep(r) ==
    \/ StartPrepare(r) \/ EnterPublication(r) \/ EditRegistry(r) \/ (\E hit \in BOOLEAN : ReadCandidate(r, hit))
    \/ (\E wrote \in BOOLEAN : SaveManifest(r, wrote))
    \/ \E selected \in Ids : EditLoaded(r, selected)
    \/ NotifyCatalog(r) \/ MarkStale(r) \/ RetireRegistration(r) \/ CheckStaleWorker(r) \/ UnlockPublication(r)
    \/ ReleaseScan(r) \/ Report(r) \/ (\E p \in Plans : Prepare(r, p))
ContinueClose ==
    RequestWorkerStop \/ SettleStoppedPeer \/ CloseWorkerSocket \/ FinishWorkerStop \/ DiscardSessionRows
\* env.clj:1575-1578,1606-1620. Marking waits for admitted publication.
DisposeIf(allowed) ==
    /\ closePhase = "open" /\ ~admission.disposed /\ allowed
    /\ admission' = [admission EXCEPT !.disposed = TRUE]
    /\ UNCHANGED <<flight, current, registration, held, snapshots, deferred, manifest, registry,
                    closePhase, contextBuild, local, calls, workerStale, stoppedBusy, workerSlot, oldEOF>>
MarkDisposed == DisposeIf(contextBuild.stage # "admitted")
CloseStep == MarkDisposed \/ MarkClosing \/ ContinueClose

Step ==
    \/ \E r \in Requests : Claim(r) \/ FlightStep(r) \/ StartDeferred(r)
                         \/ (\E ok \in BOOLEAN : ResolveDeferred(r, ok))
                         \/ ClearPendingOpener(r) \/ InvalidateManifest(r) \/ RefuseDeferred(r) \/ ClearMatchedOpener(r) \/ RunDeferred(r)
    \/ \E s \in Snapshots : Collect(s)
    \/ \E c \in Callers : CheckSandbox(c) \/ Select(c) \/ UseCache(c) \/ ClaimBuild(c) \/ Acquire(c) \/ ResolveWorkerKey(c) \/ SelectPeer(c) \/ RegisterPeerCall(c)
                         \/ FlushPeerCall(c) \/ FailPeerSend(c)
                         \/ RefuseOrWithdraw(c) \/ CancelWaiter(c) \/ SettleReply(c) \/ Release(c)
    \/ DrainOldEOF \/ OpenBuild \/ PinBuild \/ EvaluateBuild \/ AdmitPublication \/ PublishBuild \/ DropBuild \/ CloseStep \/ RetireStaleWorker

\* No enabled model step is a valid bounded end only after all issued flights report.
IssuedReported == \A r \in Requests : r <= current => flight[r].phase = "reported"
Done == /\ IssuedReported
        /\ ~ENABLED Step
        /\ UNCHANGED vars
Next == Step \/ Done

TypeOK ==
    /\ flight \in [Requests -> [phase : FlightStates, plan : Plans,
                                report : ReportKinds, allowed : BOOLEAN, fallback : Ids, selected : Ids, manifestReadValid : BOOLEAN]]
    /\ current \in Snapshots
    /\ registration \in Ids
    /\ held \in Ids
    /\ snapshots \subseteq Snapshots
    /\ deferred \in [Requests -> DeferredPhases]
    /\ manifest \in Ids
    /\ registry \in Ids
    /\ closePhase \in ClosePhases
    /\ contextBuild \in [stage : BuildStates, source : Ids, closed : BOOLEAN]
    /\ local \in Ids
    /\ calls \in [Callers -> [stage : CallStates, source : Ids, peer : WorkerGenerations \cup {0}, forgotten : BOOLEAN]]
    /\ workerSlot \in WorkerGenerations \cup {0}
    /\ oldEOF \in BOOLEAN
    /\ admission \in [lateSelect : BOOLEAN, lateRegister : BOOLEAN, oldAfterDrain : BOOLEAN,
                        oldAfterEOF : BOOLEAN, freshCall : BOOLEAN, freshBeforeDiscard : BOOLEAN,
                         disposed : BOOLEAN, admittedDisposed : BOOLEAN, usedDisposed : BOOLEAN, reservedDisposed : BOOLEAN, publishedDisposed : BOOLEAN,
                        lateBuild : BOOLEAN, freshPendingAtOldEOF : BOOLEAN]
    /\ workerStale \in BOOLEAN
    /\ stoppedBusy \in BOOLEAN

OnlyEntitledPublication == \A r \in Requests : flight[r].allowed
FailureRetainsLastGood ==
    \A r \in Requests : (flight[r].fallback # 0 /\ flight[r].phase \notin {"entered", "candidate", "registry", "manifest-written"})
                          => flight[r].selected = flight[r].fallback
ManifestHitNeedsFile == \A r \in Requests : flight[r].manifestReadValid
DeferredCallMatches == \A r \in Requests : deferred[r] # "bad-call"
ReplyKeepsLease == \A c \in Callers : OwesReply(c) => HoldsCall(c)
NoLateOldRegistration == ~admission.oldAfterDrain
NoFreshCallAfterClose == ~admission.freshCall
NoFreshRegistrationBeforeDiscard == ~admission.freshBeforeDiscard
NoRegistrationAfterOldEOF == ~admission.oldAfterEOF
NoFreshPendingAtOldEOF == ~admission.freshPendingAtOldEOF
NoLateWorkerAdmission ==
    /\ NoLateOldRegistration
    /\ NoFreshCallAfterClose
    /\ ~admission.lateSelect
    /\ ~admission.lateRegister
    /\ NoFreshRegistrationBeforeDiscard
    /\ NoRegistrationAfterOldEOF
    /\ ~admission.lateBuild
NoDisposedContextUse == /\ ~admission.usedDisposed
                        /\ ~admission.reservedDisposed
                        /\ ~admission.admittedDisposed
NoClosedSessionContext == closePhase = "closed" => local = 0
NoClosedReservation == closePhase = "closed" => contextBuild.stage = "none" \/ contextBuild.closed
OpeningKeepsSnapshot == contextBuild.stage = "opening" => contextBuild.source \in snapshots
LiveContextHasSnapshot ==
    /\ registry = 0 \/ registry \in snapshots
    /\ registration = 0 \/ registration \in snapshots
    /\ local = 0 \/ local \in snapshots
    /\ contextBuild.stage = "none" \/ contextBuild.source \in snapshots
    /\ \A r \in Requests : deferred[r] \in {"opening", "matched", "mismatch", "pending-cleared", "invalidated", "ready-to-call"}
                          => r \in snapshots
StopsOnlyIdleWorker == ~stoppedBusy
LeaseKeepsContext == \A c \in Callers : HasLease(c) => calls[c].source \in snapshots

\* Only flight progress and an idle retirement attempt have fairness.
\* A guest call or a build can block forever.
Spec == Init /\ [][Next]_vars /\ (\A r \in Requests : WF_vars(FlightStep(r)))
             /\ WF_vars(RetireStaleWorker) /\ WF_vars(ContinueClose)
             /\ WF_vars(PublishBuild) /\ WF_vars(admission.disposed /\ MarkClosing)
NoPublicationAfterDisposalMark == ~admission.publishedDisposed
DisposedRowsClear == (admission.disposed /\ local # 0) ~> (closePhase = "closed" /\ local = 0)
FlightReports == \A r \in Requests : (r <= current) ~> (flight[r].phase = "reported")
IdleStaleWorkerDrains == []<>(~workerStale \/ Busy)
====
