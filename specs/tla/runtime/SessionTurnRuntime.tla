---- MODULE SessionTurnRuntime ----
EXTENDS Integers, FiniteSets
\* WorkerLifecycle: a detach retires the captured worker, not its host thread.
\* BlockExecution: send and single eval share one turn lock per cache entry.
\* HostCallRPC: terminal claim does not imply that old host calls have stopped.
\* ExtensionReload: readiness can reject a live trusted worker.
\* SandboxGrantEpoch: live grant and settings reload use different epochs.
CONSTANT Profile, EnvLimit
VARIABLES x, q
vars == <<x, q>>
Runs == 1..2
EnvEpochs == 1..EnvLimit
Slots == 0..EnvLimit
Phases == {"unused", "queued", "dropped", "pending", "await", "acquired", "registered",
           "permit", "sampled", "locked", "checked", "inside", "out", "releasing", "done", "cancelHook"}
Stages == {"none", "claimed", "stored", "storeFailed", "archived", "emitted"}
Outcomes == {"none", "ok", "cancelled", "failed"}
Park == Profile = "park"
Rescue == Profile = "rescue"
Reaper == Profile = "reaper"
Wedge == Rescue \/ Reaper
Init ==
    /\ x = [pin |-> IF Park THEN 0 ELSE 1,
            phase |-> [r \in Runs |-> IF r = 1 /\ ~Park THEN "pending" ELSE "unused"],
            cancelled |-> FALSE, postCancel |-> FALSE, directBeforeEmit |-> FALSE, free |-> 1, leases |-> {}, granted |-> {}, semHeld |-> {},
            releaseCount |-> {}, releaseSlot |-> {}, executing |-> 0,
            missedAbandon |-> FALSE,
            stage |-> [r \in Runs |-> "none"], outcome |-> [r \in Runs |-> "none"],
            fromTimer |-> [r \in Runs |-> FALSE], claims |-> [r \in Runs |-> 0], timer |-> "idle",
            workerTried |-> {}, timerTried |-> FALSE,
            cache |-> IF Park THEN 0 ELSE 1, last |-> IF Park THEN 0 ELSE 1,
            lockOf |-> [e \in EnvEpochs |-> e], owners |-> [e \in EnvEpochs |-> 0],
            sample |-> [r \in Runs |-> 0], retired |-> {}, disposed |-> {}, condemned |-> {},
            probe |-> "ready", reload |-> "none", policyStale |-> FALSE,
            close |-> "none", reapSample |-> 0, reapTarget |-> 0, reap |-> "idle",
            entered |-> {}, staleAdmission |-> FALSE, wrongCondemn |-> FALSE, wrongFresh |-> FALSE,
            reapedActive |-> FALSE, removedReplacement |-> FALSE]
    /\ q = [gateway |-> "old", row |-> "running", parked |-> FALSE,
            runKey |-> 1, token |-> FALSE, read |-> "none", claim |-> 0,
            rejectedClaim |-> FALSE, staleClaim |-> FALSE, lateEvent |-> FALSE,
            checked |-> FALSE, reserved |-> FALSE, newer |-> FALSE, resumed |-> FALSE]

CanRelease(r) == r \in x.granted /\ r \in x.leases
Owned(e) == x.owners[x.lockOf[e]]
CanBuild == x.last < EnvLimit

\* gateway/state.clj:6900-6950, 6982-7031, 7064-7088.
SubmitQueued ==
    /\ x.phase[2] = "unused" /\ x.pin # 0
    /\ (~Wedge \/ x.cancelled)
    /\ x' = [x EXCEPT !.phase[2] = "queued", !.postCancel = x.cancelled]
SubmitDirect ==
    /\ x.phase[2] = "unused" /\ x.pin = 0
    /\ x' = [x EXCEPT !.pin = 2, !.phase[2] = "pending", !.directBeforeEmit = x.stage[1] # "emitted"]
\* gateway/state.clj:6618-6665, 6787-6824. This is the after-terminal drain path.
Admit ==
    /\ x.pin = 0 /\ x.phase[2] = "queued" /\ x.stage[1] = "emitted"
    /\ (x.outcome[1] # "cancelled" \/ x.postCancel)
    \* If the old run failed, this action is an explicit user resume.
    /\ x' = [x EXCEPT !.pin = 2, !.phase[2] = "pending"]

\* gateway/state.clj:6483-6505, 6551-6572. The worker and hook race for one ticket.
StartWorker(r) ==
    /\ x.phase[r] = "pending"
    /\ x' = [x EXCEPT !.phase[r] = "await"]
CancelSignal ==
    /\ x.pin = 1 /\ ~x.cancelled
    /\ (~Wedge \/ x.phase[1] = "inside")
    /\ x' = [x EXCEPT !.cancelled = TRUE,
                      !.phase[2] = IF @ = "queued" THEN "dropped" ELSE @]
CancelPending ==
    /\ x.phase[1] = "pending" /\ x.cancelled
    /\ x' = [x EXCEPT !.phase[1] = "cancelHook"]
\* gateway/state.clj:780-794,6505-6507. The semaphore, flag and gauge are distinct.
AcquirePermit(r) ==
    /\ x.phase[r] = "await" /\ x.free > 0 /\ ~(r = 1 /\ x.cancelled)
    /\ x' = [x EXCEPT !.phase[r] = "acquired", !.semHeld = @ \cup {r},
                      !.granted = @ \cup {r}, !.free = @ - 1]
RegisterLease(r) ==
    /\ x.phase[r] = "acquired"
    /\ x' = [x EXCEPT !.phase[r] = "registered", !.leases = @ \cup {r}]
CountExecuting(r) ==
    /\ x.phase[r] = "registered"
    /\ x' = [x EXCEPT !.phase[r] = "permit", !.executing = @ + 1]
WaitCancelled ==
    /\ x.phase[1] \in {"await", "permit", "sampled"} /\ x.cancelled /\ ~Rescue
    /\ x' = [x EXCEPT !.phase[1] = "out", !.sample[1] = 0]

\* loop/environment.clj:2294-2309, 2445-2454. The wait keeps the sampled entry.
Build ==
    /\ x.cache = 0 /\ CanBuild
    /\ \E r \in Runs : x.phase[r] = "permit"
    /\ x' = [x EXCEPT !.cache = x.last + 1, !.last = @ + 1,
                      !.policyStale = FALSE, !.probe = "ready"]
Sample(r) ==
    /\ x.phase[r] = "permit" /\ x.cache # 0
    /\ x' = [x EXCEPT !.sample[r] = x.cache, !.phase[r] = "sampled"]
Lock(r) ==
    LET e == x.sample[r] IN
    /\ x.phase[r] = "sampled"
    /\ Owned(e) = 0
    /\ x' = [x EXCEPT !.owners[x.lockOf[e]] = r, !.phase[r] = "locked"]
RetryStale(r) ==
    LET e == x.sample[r] IN
    /\ x.phase[r] = "locked" /\ e # x.cache
    /\ x' = [x EXCEPT !.owners[x.lockOf[e]] = 0, !.phase[r] = "permit", !.sample[r] = 0]
CheckIdentity(r) ==
    LET e == x.sample[r] IN
    /\ x.phase[r] = "locked" /\ e = x.cache
    /\ x' = [x EXCEPT !.phase[r] = "checked", !.staleAdmission = @ \/ e # x.cache]

\* loop/environment.clj:2380-2399, 2455-2473. A busy condemned lock can stay held.
DetachBusy(r) ==
    LET e == x.sample[r] IN
    /\ x.phase[r] = "sampled" /\ e = x.cache /\ e \in x.condemned
    /\ Owned(e) # 0
    /\ x' = [x EXCEPT !.cache = 0, !.retired = @ \cup {e},
                      !.sample[r] = 0, !.phase[r] = "permit"]
DetachUnsafe(r) ==
    LET e == x.sample[r] IN
    /\ x.phase[r] = "checked" /\ e = x.cache /\ ~x.policyStale /\ x.probe = "unsafe"
    /\ x' = [x EXCEPT !.cache = 0, !.retired = @ \cup {e}, !.owners[x.lockOf[e]] = 0,
                      !.sample[r] = 0, !.phase[r] = "permit"]

\* python/env.clj:1688-1716. A live worker can fail the readiness check.
LoseReady ==
    /\ Profile = "turn" /\ x.phase[1] = "out" /\ x.cache = 1
    /\ Owned(1) = 0 /\ x.probe = "ready"
    /\ x' = [x EXCEPT !.probe = "unsafe"]
\* loop/environment.clj:1042-1112, 2311-2341, 2487-2503. Recycle keeps the lock.
Reload ==
    /\ Profile = "turn" /\ x.reload = "none" /\ x.cache = 1
    /\ x' = [x EXCEPT !.reload = "changed", !.policyStale = TRUE]
Enter(r) ==
    LET e == x.sample[r] IN
    /\ x.phase[r] = "checked"
    /\ (e # x.cache \/ x.policyStale \/ x.probe = "ready")
    /\ (~x.policyStale \/ CanBuild)
    /\ x' = IF x.policyStale
            THEN [x EXCEPT !.phase[r] = "inside", !.entered = @ \cup {r},
                           !.sample[r] = x.last + 1,
                           !.lockOf[x.last + 1] = x.lockOf[e], !.retired = @ \cup {e}, !.disposed = @ \cup {e},
                           !.cache = x.last + 1, !.last = @ + 1, !.policyStale = FALSE,
                           !.probe = "ready", !.condemned = @ \ {e}]
            ELSE [x EXCEPT !.phase[r] = "inside", !.entered = @ \cup {r},
                           !.condemned = @ \ {e}]

\* loop.clj:424-430 and loop/environment.clj:2504-2516. Leave uses the held lock.
Leave(r) ==
    LET e == x.sample[r] IN
    /\ IF x.phase[r] = "checked" THEN e # x.cache ELSE x.phase[r] = "inside"
    /\ (x.stage[r] # "claimed" \/ x.fromTimer[r])
    /\ ~(Rescue /\ r = 1)
    /\ (~Reaper \/ r = 2 \/ x.timer = "done")
    /\ x' = [x EXCEPT !.owners[x.lockOf[e]] = 0, !.phase[r] = "out", !.sample[r] = 0]
\* loop.clj:458-477. Explicit close can force disposal; it is not the idle reaper.
Close ==
    /\ Profile = "turn" /\ x.close = "none" /\ x.cache # 0
    /\ x' = [x EXCEPT !.close = "done", !.retired = @ \cup {x.cache},
                      !.disposed = @ \cup {x.cache}, !.cache = 0]

\* gateway/state.clj:5244-5257. Lease release comes before the session pin read.
TimerRelease ==
    /\ x.cancelled /\ x.timer = "idle"
    /\ (~Wedge \/ x.phase[2] = "queued")
    /\ x' = IF CanRelease(1)
            THEN [x EXCEPT !.timer = "releasing", !.leases = @ \ {1}, !.releaseCount = @ \cup {1}]
            ELSE [x EXCEPT !.timer = "released",
                           !.missedAbandon = @ \/ x.phase[1] = "acquired"]
TimerReleaseDone ==
    /\ x.timer = "releasing" /\ 1 \notin (x.releaseCount \cup x.releaseSlot)
    /\ x' = [x EXCEPT !.timer = "released"]
TimerRead ==
    /\ x.timer = "released"
    /\ x' = [x EXCEPT !.timer = IF x.pin = 1 THEN "willLand" ELSE "done"]
\* gateway/state.clj:5124-5175, 6241-6267, 6340-6379, 6414-6430.
\* loop/turn.clj:612-629 claims and writes before the turn lock is released.
Claim(r, timer, outcome) ==
    /\ x.stage[r] = "none"
    /\ IF timer THEN r = 1 /\ x.timer = "willLand" /\ ~x.timerTried
                ELSE r \notin x.workerTried /\ (x.phase[r] \in {"out", "cancelHook"} \/
                     (x.phase[r] = "inside" /\ ~(Wedge /\ r = 1)))
    /\ IF r = 1 /\ x.cancelled THEN outcome = "cancelled"
          ELSE outcome \in {"ok", "failed"}
    /\ x' = [x EXCEPT !.stage[r] = "claimed", !.fromTimer[r] = timer,
                      !.claims[r] = @ + 1, !.outcome[r] = outcome,
                      !.workerTried = IF timer THEN @ ELSE @ \cup {r},
                      !.timerTried = @ \/ timer]
Persist(r, ok) ==
    /\ x.stage[r] = "claimed" /\ (~Wedge \/ ok)
    /\ x' = [x EXCEPT !.stage[r] = IF ok THEN "stored" ELSE "storeFailed"]
Archive(r) ==
    /\ x.stage[r] \in {"stored", "storeFailed"}
    /\ (x.fromTimer[r] \/ x.phase[r] \in {"out", "cancelHook"})
    /\ x' = [x EXCEPT !.stage[r] = "archived", !.pin = IF @ = r THEN 0 ELSE @]
Emit(r) ==
    /\ x.stage[r] = "archived"
    /\ x' = [x EXCEPT !.stage[r] = "emitted"]
\* gateway/state.clj:6490-6495, 6529. A thawed worker runs its own finally.
WorkerRelease(r) ==
    /\ x.phase[r] \in {"out", "cancelHook"}
    /\ (x.stage[r] = "emitted" \/ x.fromTimer[r])
    /\ x' = IF CanRelease(r)
            THEN [x EXCEPT !.phase[r] = "releasing", !.leases = @ \ {r}, !.releaseCount = @ \cup {r}]
            ELSE [x EXCEPT !.phase[r] = "done"]
\* gateway/state.clj:796-799. The flag CAS precedes the gauge and semaphore updates.
CountRelease(r) ==
    /\ r \in x.releaseCount
    /\ x' = [x EXCEPT !.releaseCount = @ \ {r}, !.releaseSlot = @ \cup {r}, !.executing = @ - 1]
FreePermit(r) ==
    /\ r \in x.releaseSlot
    /\ x' = [x EXCEPT !.releaseSlot = @ \ {r}, !.semHeld = @ \ {r}, !.free = @ + 1]
WorkerReleaseDone(r) ==
    /\ x.phase[r] = "releasing" /\ r \notin (x.releaseCount \cup x.releaseSlot)
    /\ x' = [x EXCEPT !.phase[r] = "done"]

\* gateway/state.clj:5257-5267 then loop/environment.clj:2401-2414.
\* land! can emit and drain; the timer looks up the cache only after that call.
Condemn ==
    /\ x.timer = "willLand"
    /\ x.stage[1] # "none" /\ (x.stage[1] = "emitted" \/ ~x.fromTimer[1])
    /\ x' = [x EXCEPT !.timer = "done",
                      !.condemned = IF x.cache = 0 THEN @ ELSE @ \cup {x.cache},
                      !.wrongCondemn = @ \/ IF x.cache = 0 THEN FALSE
                                      ELSE Owned(x.cache) = 2 /\ x.phase[2] = "inside",
                      !.wrongFresh = @ \/ IF x.cache <= 1 THEN FALSE
                                    ELSE Owned(x.cache) = 2 /\ x.phase[2] = "inside"]
\* loop/environment.clj:1436-1463, 1525, 1558. Forced pressure uses zero idle time.
ReadReap ==
    /\ Reaper /\ x.reap = "idle" /\ x.cache # 0
    /\ x' = [x EXCEPT !.reapSample = x.cache, !.reap = "sampled"]
LockReap ==
    LET e == x.reapSample IN
    /\ x.reap = "sampled" /\ Owned(e) = 0
    /\ x' = [x EXCEPT !.owners[x.lockOf[e]] = 3, !.reap = "locked"]
ReadReapTarget ==
    /\ x.reap = "locked"
    /\ x' = [x EXCEPT !.reapTarget = x.cache,
                      !.reap = IF x.cache = 0 THEN "unlock" ELSE "read"]
DisposeReapTarget ==
    LET e == x.reapTarget IN
    /\ x.reap = "read"
    /\ x' = [x EXCEPT !.reap = "disposed", !.retired = @ \cup {e}, !.disposed = @ \cup {e},
                      !.reapedActive = @ \/ (\E r \in Runs : x.phase[r] = "inside" /\ x.sample[r] = e)]
RemoveReapKey ==
    /\ x.reap = "disposed"
    /\ x' = [x EXCEPT !.reap = "unlock", !.cache = 0,
                      !.removedReplacement = @ \/ x.cache \notin {0, x.reapTarget}]
UnlockReap ==
    /\ x.reap = "unlock"
    /\ x' = [x EXCEPT !.owners[x.lockOf[x.reapSample]] = 0, !.reap = "done"]

CoreNext ==
    \/ SubmitQueued \/ SubmitDirect \/ Admit \/ CancelSignal \/ CancelPending \/ WaitCancelled \/ Build
    \/ LoseReady \/ Reload \/ Close \/ TimerRelease \/ TimerReleaseDone \/ TimerRead \/ Condemn
    \/ ReadReap \/ LockReap \/ ReadReapTarget \/ DisposeReapTarget \/ RemoveReapKey \/ UnlockReap
    \/ \E r \in Runs : StartWorker(r) \/ AcquirePermit(r) \/ RegisterLease(r) \/ CountExecuting(r) \/
                       Sample(r) \/ Lock(r) \/ RetryStale(r) \/ CheckIdentity(r) \/
                       DetachBusy(r) \/ DetachUnsafe(r) \/ Enter(r) \/ Leave(r) \/ Archive(r) \/ Emit(r) \/
                       WorkerRelease(r) \/ CountRelease(r) \/ FreePermit(r) \/ WorkerReleaseDone(r)
    \/ \E r \in Runs, t \in BOOLEAN, outcome \in Outcomes : Claim(r, t, outcome)
    \/ \E r \in Runs, ok \in BOOLEAN : Persist(r, ok)

\* Park uses one turn ID and two run keys. Restart stops all old JVM threads.
\* gateway/state.clj:6270-6272, 6551-6572, 8138-8158.
ForceDrain ==
    /\ q.gateway = "old" /\ ~q.token /\ ~q.parked
    /\ q' = [q EXCEPT !.token = TRUE]
\* gateway/state.clj:5756-5781. The pending row already exists (clean or forced).
ParkOld ==
    /\ q.gateway = "old" /\ ~q.parked /\ q.row = "running"
    /\ q' = [q EXCEPT !.parked = TRUE, !.runKey = 0]
\* gateway/state.clj:5251-5257, 5159-5175. Registry read and map CAS are separate.
ReadOldClaim ==
    /\ q.gateway = "old" /\ q.token /\ q.read = "none"
    /\ q' = [q EXCEPT !.read = IF q.runKey = 1 THEN "accept" ELSE "reject"]
TakeOldClaim ==
    /\ q.gateway = "old" /\ q.token /\ q.claim = 0
    /\ q.read # "none"
    /\ q.read # "reject"
    /\ q' = [q EXCEPT !.claim = 1, !.staleClaim = q.runKey # 1,
                      !.rejectedClaim = q.read = "reject"]
\* gateway/state.clj:6414-6429 and 645-665. A parked row cannot be archived,
\* but that does not prevent the backstop from writing the DB and appending.
StoreOldTerminal ==
    /\ q.gateway = "old" /\ q.claim = 1 /\ q.row = "running"
    /\ q' = [q EXCEPT !.row = "cancelled"]
EmitOldTerminal ==
    /\ q.gateway = "old" /\ q.claim = 1 /\ q.row = "cancelled" /\ ~q.lateEvent
    /\ q.parked
    /\ q' = [q EXCEPT !.lateEvent = TRUE]
Restart ==
    /\ q.gateway = "old" /\ q.parked
    /\ q' = [q EXCEPT !.gateway = "new", !.claim = 0, !.read = "none", !.token = FALSE]
\* gateway/state.clj:7392-7412, 7432-7479. Check durable row, claim, then recheck.
ReadResume ==
    /\ q.gateway = "new" /\ q.parked /\ ~q.checked /\ q.row = "running" /\ ~q.newer
    /\ q' = [q EXCEPT !.checked = TRUE]
RejectNewerEarly ==
    /\ q.gateway = "new" /\ q.parked /\ ~q.checked /\ q.row = "running" /\ q.newer
    /\ q' = [q EXCEPT !.row = "interrupted", !.parked = FALSE]
StoreNewer ==
    /\ q.gateway = "new" /\ q.row = "running" /\ ~q.reserved /\ ~q.newer
    /\ q' = [q EXCEPT !.newer = TRUE]
ReserveResume ==
    /\ q.gateway = "new" /\ q.checked /\ ~q.reserved /\ q.row = "running"
    /\ q' = [q EXCEPT !.reserved = TRUE]
FinishResume ==
    /\ q.gateway = "new" /\ q.parked /\ q.reserved /\ q.row = "running"
    /\ ~q.newer
    /\ q' = [q EXCEPT !.runKey = 2, !.resumed = TRUE, !.parked = FALSE]
RejectNewerLate ==
    /\ q.gateway = "new" /\ q.parked /\ q.reserved /\ q.row = "running" /\ q.newer
    /\ q' = [q EXCEPT !.row = "interrupted", !.parked = FALSE]
DropParked ==
    /\ q.gateway = "new" /\ q.parked /\ q.row = "cancelled"
    /\ q' = [q EXCEPT !.parked = FALSE]
ParkNext == ForceDrain \/ ParkOld \/ ReadOldClaim \/ TakeOldClaim \/ StoreOldTerminal \/
            EmitOldTerminal \/ Restart \/ ReadResume \/ StoreNewer \/ ReserveResume \/
            FinishResume \/ RejectNewerEarly \/ RejectNewerLate \/ DropParked
Next == IF Park THEN ParkNext /\ UNCHANGED x ELSE CoreNext /\ UNCHANGED q

TypeOK ==
    /\ x.pin \in 0..2 /\ x.phase \in [Runs -> Phases] /\ x.free \in 0..2
    /\ x.leases \subseteq x.granted /\ x.semHeld \subseteq x.granted /\ x.granted \subseteq Runs
    /\ x.releaseCount \subseteq x.granted /\ x.releaseSlot \subseteq x.granted
    /\ x.executing \in (-2)..2 /\ x.missedAbandon \in BOOLEAN /\ x.stage \in [Runs -> Stages]
    /\ x.outcome \in [Runs -> Outcomes] /\ x.fromTimer \in [Runs -> BOOLEAN]
    /\ x.claims \in [Runs -> 0..2]
    /\ x.workerTried \subseteq Runs /\ x.timerTried \in BOOLEAN
    /\ x.cancelled \in BOOLEAN /\ x.postCancel \in BOOLEAN /\ x.directBeforeEmit \in BOOLEAN
    /\ x.timer \in {"idle", "releasing", "released", "willLand", "done"}
    /\ x.probe \in {"ready", "unsafe"} /\ x.reload \in {"none", "changed"}
    /\ x.policyStale \in BOOLEAN /\ x.close \in {"none", "done"}
    /\ x.reapSample \in Slots /\ x.reapTarget \in Slots
    /\ x.reap \in {"idle", "sampled", "locked", "read", "disposed", "unlock", "done"}
    /\ x.staleAdmission \in BOOLEAN /\ x.wrongCondemn \in BOOLEAN /\ x.wrongFresh \in BOOLEAN
    /\ x.reapedActive \in BOOLEAN /\ x.removedReplacement \in BOOLEAN
    /\ x.cache \in Slots /\ x.last \in Slots /\ x.sample \in [Runs -> Slots]
    /\ x.lockOf \in [EnvEpochs -> EnvEpochs] /\ x.owners \in [EnvEpochs -> 0..3]
    /\ x.disposed \subseteq x.retired /\ x.retired \subseteq EnvEpochs
    /\ x.condemned \subseteq EnvEpochs /\ x.entered \subseteq Runs
    /\ q.gateway \in {"old", "new"} /\ q.runKey \in 0..2 /\ q.claim \in 0..1
    /\ q.row \in {"running", "cancelled", "interrupted"}
    /\ q.read \in {"none", "accept", "reject"}
    /\ q.parked \in BOOLEAN /\ q.token \in BOOLEAN /\ q.rejectedClaim \in BOOLEAN
    /\ q.staleClaim \in BOOLEAN /\ q.lateEvent \in BOOLEAN /\ q.checked \in BOOLEAN
    /\ q.reserved \in BOOLEAN /\ q.newer \in BOOLEAN /\ q.resumed \in BOOLEAN
NoDuplicateClaim == \A r \in Runs : x.claims[r] <= 1
PermitConserved == x.free + Cardinality(x.semHeld) = 1
NoMissedAbandon == ~x.missedAbandon
NoDirectBeforeEmit == ~x.directBeforeEmit
NonnegativeExecuting == x.executing >= 0
NoStaleLockAdmission == ~x.staleAdmission
NoSuccessorCondemn == ~x.wrongCondemn
NoFreshSuccessorCondemn == ~x.wrongFresh
NoReapActive == ~x.reapedActive
NoRemoveReplacement == ~x.removedReplacement
NoRejectedClaim == ~q.rejectedClaim
NoParkedClaim == ~q.staleClaim
NoOldParkedEvent == ~q.lateEvent
NoResumeOverNewer == ~(q.resumed /\ q.newer)

Step(a) == a /\ UNCHANGED q
RescueSpec == Init /\ [][Next]_vars
    /\ WF_vars(Step(CancelSignal)) /\ WF_vars(Step(SubmitQueued))
    /\ WF_vars(Step(TimerRelease)) /\ WF_vars(Step(TimerReleaseDone)) /\ WF_vars(Step(TimerRead))
    /\ WF_vars(Step(Claim(1, TRUE, "cancelled"))) /\ WF_vars(Step(Persist(1, TRUE)))
    /\ WF_vars(Step(Archive(1))) /\ WF_vars(Step(Emit(1)))
    /\ WF_vars(Step(Condemn)) /\ WF_vars(Step(Admit)) /\ WF_vars(Step(Build))
    /\ \A r \in Runs : WF_vars(Step(StartWorker(r))) /\ WF_vars(Step(AcquirePermit(r)))
                       /\ WF_vars(Step(RegisterLease(r))) /\ WF_vars(Step(CountExecuting(r)))
                       /\ WF_vars(Step(CountRelease(r))) /\ WF_vars(Step(FreePermit(r)))
                       /\ WF_vars(Step(Sample(r))) /\ WF_vars(Step(Lock(r)))
                       /\ WF_vars(Step(CheckIdentity(r))) /\ WF_vars(Step(DetachBusy(r)))
                       /\ WF_vars(Step(Enter(r)))
FreshAfterWedge == (1 \in x.entered) ~> (2 \in x.entered /\ x.last = 2)
ParkStep(a) == a /\ UNCHANGED x
ParkSpec == Init /\ [][Next]_vars
    /\ WF_vars(ParkStep(ReadResume)) /\ WF_vars(ParkStep(ReserveResume))
    /\ WF_vars(ParkStep(FinishResume)) /\ WF_vars(ParkStep(RejectNewerEarly))
    /\ WF_vars(ParkStep(RejectNewerLate)) /\ WF_vars(ParkStep(DropParked))
ParkFate == (q.gateway = "new" /\ q.parked) ~> ~q.parked
====
