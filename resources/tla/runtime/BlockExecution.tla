---- MODULE BlockExecution ----
EXTENDS Naturals, GuestRuntimeIdentity

\* One SessionId and TurnRunKey, two InvocationIds, two WorkerGenerations.
\* WorkerLifecycle owns process fences; HostCallRPC owns reply and peer identity.
\* SessionTurnRuntime owns submit admission; SandboxGrantEpoch owns grant refresh.
CONSTANTS Adversarial, AwaitFault, FollowNext
VARIABLE s

Paths == {"wall", "hook", "await-error"}
Sources == {"user", "watchdog"}
Stop == [stage |-> "idle", snap |-> FALSE, target |-> FALSE, answer |-> "none", watch |-> "idle"]

Init == s = [phase |-> "register", hook |-> "new", synchronous |-> FALSE,
              reason |-> "none", first |-> "none", flag |-> FALSE, registryClosed |-> FALSE,
              cancel |-> [c \in Sources |-> "idle"],
              park |-> "unused", sample |-> "none", expired |-> FALSE,
              waiter |-> "queued", guest |-> "none", callOpen |-> FALSE, activeTag |-> 0,
              oldClearedNext |-> FALSE,
              awaitFailed |-> FALSE, outputBeforeRenew |-> TRUE,
              stop |-> [k \in Paths |-> Stop],
              claims |-> 0, retired |-> FALSE, down |-> FALSE,
              before |-> FALSE, after |-> FALSE, output |-> "none",
              disposed |-> FALSE, renewed |-> FALSE,
              renewAfterFlag |-> FALSE, renewAfterDispose |-> FALSE,
              earlyWall |-> FALSE, earlyWatch |-> FALSE,
              outcome |-> "none", next |-> "none",
              nextInvocation |-> 0, nextGeneration |-> 0]

WaiterDone == s.waiter \in {"ok", "error", "cancelled"}
StillOwed == s.guest \in {"registered", "writing", "sent", "entered", "exited"}
MayRun == s.guest \in {"writing", "sent", "entered"}
Taken(k) == s.stop[k].snap /\ StillOwed

\* cancellation.clj:225-237: reason, flag, and drain share the cancel lock.
Stamp(c) == /\ Adversarial /\ s.cancel[c] = "idle"
            /\ \A d \in Sources : s.cancel[d] \in {"idle", "drained"}
            /\ s' = [s EXCEPT !.cancel[c] = "stamped",
                               !.reason = IF @ = "none" THEN c ELSE @,
                               !.first = IF \A d \in Sources : s.cancel[d] = "idle" THEN c ELSE @]
SetFlag(c) == /\ s.cancel[c] = "stamped"
              /\ s' = [s EXCEPT !.flag = TRUE, !.cancel[c] = "flagged"]
Drain(c) == /\ s.cancel[c] = "flagged"
            /\ s' = [s EXCEPT !.cancel[c] = "drained", !.registryClosed = TRUE,
                               !.hook = IF @ = "queued" THEN "claimed" ELSE @]

\* cancellation.clj:182-196: a CAS retry sees the closed registry and fires inline.
ReadRegistration == /\ s.phase = "register" /\ s.hook = "new"
                    /\ s' = IF s.flag \/ s.registryClosed
                            THEN [s EXCEPT !.hook = "claimed", !.synchronous = TRUE]
                            ELSE [s EXCEPT !.hook = "read-open"]
Register == /\ s.hook = "read-open"
            /\ s' = IF s.registryClosed
                    THEN [s EXCEPT !.hook = "claimed", !.synchronous = TRUE]
                    ELSE [s EXCEPT !.hook = "queued", !.phase = "await"]

\* loop/python_exec.clj:624-701; env.clj:1781-1797,2341-2345.
\* The first host future can run before its hook is ready.
TagCall == /\ s.waiter = "queued" /\ ~s.down
           /\ s' = [s EXCEPT !.waiter = "running", !.guest = "tagged", !.callOpen = TRUE, !.activeTag = 1]
\* worker_peer.clj:145-153: the reply can be pending before the request is sent.
RegisterReply == /\ s.guest = "tagged" /\ ~s.down
                 /\ s' = [s EXCEPT !.guest = "registered"]
\* worker_peer.clj:50-79: a submitted write runs on its own executor. A
\* caller interrupt does not cancel it, and does not retract a sent request.
QueueWrite == /\ s.guest = "registered" /\ ~s.down
              /\ s' = [s EXCEPT !.guest = "writing"]
SendCall == /\ s.guest = "writing" /\ ~s.down
            /\ s' = [s EXCEPT !.guest = "sent"]
\* Worker.java:206-230: dispatch installs a call target; exit removes it.
EnterGuest == /\ s.guest = "sent" /\ s' = [s EXCEPT !.guest = "entered"]
ExitGuest == /\ s.guest = "entered" /\ s' = [s EXCEPT !.guest = "exited"]
\* worker_peer.clj:200-210: the real reply belongs to the first request.
ReceiveFirstReply == /\ s.guest = "exited" /\ s' = [s EXCEPT !.guest = "replied"]
\* env.clj:1792-1797: clear the host tag as the host exits. A cancelled
\* waiter can leave even while its RPC reply is owed.
CanClearTag == s.activeTag = 1
UntagCall == /\ s.callOpen
             /\ s.down \/ s.guest = "replied"
                \/ (s.guest \in {"sent", "entered", "exited"} /\ s.waiter = "cancelled")
             /\ s' = [s EXCEPT !.callOpen = FALSE,
                                !.activeTag = IF CanClearTag THEN 0 ELSE @,
                                !.oldClearedNext = CanClearTag /\ s.activeTag = 2]
\* A reply that contains a guest error can still return normally to the host
\* waiter. SandboxPersistence checks which returned outcomes can be saved.
ReturnWaiter(ok) == /\ s.waiter = "running" /\ s.guest = "replied" /\ ~s.callOpen
                    /\ s' = [s EXCEPT !.waiter = IF ok THEN "ok" ELSE "error"]

\* runtime_settings.clj:318-326,364-385: a park can move a sampled wall.
\* The wall rechecks the deadline under lock before it returns the sentinel.
Park == /\ Adversarial /\ s.phase = "await" /\ s.park = "unused"
        /\ s.guest = "entered"
        /\ s' = [s EXCEPT !.park = "held"]
Unpark == /\ s.park = "held" /\ s' = [s EXCEPT !.park = "spent"]
ReadDeadline == /\ s.phase = "await" /\ s.park # "held"
                /\ s.sample = "none" /\ ~WaiterDone
                /\ s' = [s EXCEPT !.sample = s.park]
CheckDeadline == /\ s.phase = "await" /\ s.sample # "none"
                 /\ s' = IF s.sample = s.park
                         THEN [s EXCEPT !.phase = "dispose", !.expired = TRUE,
                                         !.sample = "none", !.earlyWall = (s.sample # s.park)]
                         ELSE [s EXCEPT !.sample = "none"]
TakeResult == /\ s.phase = "await" /\ s.waiter \in {"ok", "error"}
              /\ s' = [s EXCEPT !.phase = "dispose", !.sample = "none"]
\* loop/python_exec.clj:722-730: deref can throw when the future was cancelled,
\* or the host await thread was interrupted. The catch runs a distinct stop
\* before finally disposes the hook, without joining its unwind watcher.
ThrowAwait == /\ s.phase = "await"
              /\ s.waiter = "cancelled" \/ AwaitFault
              /\ s' = [s EXCEPT !.phase = "await-error", !.sample = "none", !.awaitFailed = TRUE]
AfterAwaitStop == /\ s.phase = "await-error" /\ s.stop["await-error"].stage = "returned"
                  /\ s' = [s EXCEPT !.phase = "dispose"]
\* cancellation.clj:194-196. Dispose does not revoke a hook that drain
\* already took. Dispose precedes the wall stop, but follows the catch stop.
DisposeHook == /\ s.phase = "dispose"
               /\ s' = [s EXCEPT !.hook = IF @ = "queued" THEN "disposed" ELSE @,
                                  !.phase = IF s.expired THEN "before"
                                         ELSE IF s.awaitFailed \/ s.waiter = "error"
                                              THEN "stdout-error" ELSE "result"]

\* loop/python_exec.clj:163-179,703-712,739-746; env.clj:1771-1779.
\* The snapshot is before the control request. One real reply is enough.
ReadBeforeRetire == /\ s.phase = "before"
                    /\ s' = [s EXCEPT !.phase = "wall", !.before = s.retired]
Snapshot(k) == /\ s.stop[k].stage = "idle"
               /\ CASE k = "wall" -> s.phase = "wall"
                    [] k = "hook" -> s.hook = "claimed"
                    [] OTHER -> s.phase = "await-error"
               /\ s' = [s EXCEPT !.stop[k].stage = "select", !.stop[k].snap = StillOwed,
                                  !.hook = IF k = "hook" THEN "started" ELSE @]
\* env.clj:1808-1819 reads the invocation after the reply snapshot.
SelectTarget(k) == /\ s.stop[k].stage = "select"
                   /\ s' = [s EXCEPT !.stop[k].stage = "control",
                                      !.stop[k].target = s.activeTag = 1]
\* worker.clj:1301-1303,1386-1438; Worker.java:225-230,316-325.
\* False is legal before dispatch or after exit. No target is also false.
\* Failure and expiry are not false.
Resolve(k, a) == /\ s.stop[k].stage = "control"
                 /\ LET active == s.stop[k].target /\ s.guest = "entered" /\ ~s.down
                    IN CASE a = "true" -> active
                         [] a = "false" -> ~active
                         [] OTHER -> s.stop[k].target /\ a \in {"error", "deadline"}
                 /\ s' = [s EXCEPT !.stop[k].stage = IF a \in {"error", "deadline"}
                                                    THEN "retire" ELSE "answered",
                                    !.stop[k].answer = a]
\* loop/python_exec.clj:181-191,739-746. Even a false wall answer needs a wait. The wall joins, but
\* the cancel hook returns without waiting. False also cancels the waiter.
WatchIfNeeded(k) == /\ s.stop[k].stage = "answered"
                    /\ s' = [s EXCEPT !.stop[k].stage = "finish",
                                       !.stop[k].watch = IF k = "wall" \/ s.stop[k].answer = "true" \/ s.stop[k].snap
                                                         THEN "watching" ELSE "idle"]
\* Only the wall branch joins. It cancels the waiter after the join when
\* control returned false. The other paths do not wait for their watcher.
JoinWall == /\ s.stop["wall"].stage = "finish"
            /\ s.stop["wall"].watch = "done"
            /\ s' = [s EXCEPT !.stop["wall"].stage = "joined"]
FinishStop(k) == /\ IF k = "wall" THEN s.stop[k].stage = "joined"
                                      \/ (s.stop[k].stage = "finish" /\ s.stop[k].watch = "idle")
                                  ELSE s.stop[k].stage = "finish"
                 /\ s' = [s EXCEPT !.stop[k].stage = "returned",
                                    !.hook = IF k = "hook" THEN "ran" ELSE @,
                                    !.phase = IF k = "hook" /\ s.synchronous THEN "await" ELSE @,
                                    !.waiter = IF s.stop[k].answer # "true" /\ ~WaiterDone
                                               THEN "cancelled" ELSE @]

\* loop/python_exec.clj:139-161. Guest replies are different from the host future.
FutureReady(k) == IF k = "wall" THEN s.waiter = "ok" ELSE WaiterDone
WatchReady(k) == FutureReady(k) /\ ~Taken(k)
WatchComplete(k) == /\ s.stop[k].watch = "watching" /\ WatchReady(k)
                    /\ s' = [s EXCEPT !.stop[k].watch = "done",
                                       !.earlyWatch = @ \/ Taken(k)]
WatchDeadline(k) == /\ s.stop[k].watch = "watching" /\ ~WatchReady(k)
                    /\ s' = [s EXCEPT !.stop[k].watch = "retire"]

\* loop/python_exec.clj:109-137; env.clj:1755-1767. The CAS marks retirement
\* before teardown returns. A losing attempt does not wait for the owner.
CanClaim == ~s.retired
Retire(k, w) == /\ (IF w THEN s.stop[k].watch ELSE s.stop[k].stage) = "retire"
                /\ s' = [s EXCEPT !.retired = TRUE,
                              !.claims = IF CanClaim THEN @ + 1 ELSE @,
                              !.stop[k].stage = IF w THEN @ ELSE (IF CanClaim THEN "owned" ELSE "answered"),
                              !.stop[k].watch = IF ~w THEN @ ELSE (IF CanClaim THEN "owned" ELSE "done"),
                              !.waiter = IF ~CanClaim /\ ~WaiterDone THEN "cancelled" ELSE @]
FinishRetire(k, w) == /\ (IF w THEN s.stop[k].watch ELSE s.stop[k].stage) = "owned"
                      /\ s' = [s EXCEPT !.down = TRUE, !.guest = "gone",
                                     !.stop[k].stage = IF w THEN @ ELSE "answered",
                                     !.stop[k].watch = IF w THEN "done" ELSE @,
                                     !.waiter = IF WaiterDone THEN @ ELSE "cancelled"]

\* loop/python_exec.clj:742-774: after control returns, read retirement, recover
\* stdout, then read the turn flag before renewing the sandbox.
AfterWallStop == /\ s.phase = "wall" /\ s.stop["wall"].stage = "returned"
                 /\ s' = [s EXCEPT !.phase = "stdout", !.after = s.retired]
RecoverOutput == /\ s.phase \in {"stdout", "stdout-error"}
                 /\ s' = [s EXCEPT !.output = IF s.waiter \in {"ok", "error"}
                                               THEN "future-or-partial" ELSE "partial",
                                    !.phase = IF s.phase = "stdout" THEN "decide" ELSE "result"]
ReadRenewal == /\ s.phase = "decide"
               /\ s' = [s EXCEPT !.phase = IF s.after /\ ~s.before /\ ~s.flag
                                           THEN "renew" ELSE "result"]
\* env.clj:1621-1632,1655-1663: dispose and renewal serialize on the slot.
\* Renewal creates an unbuilt slot; this action does not start a process.
DisposeEnv == /\ Adversarial /\ (s.phase \in {"stdout", "decide", "renew"}
                                 \/ (s.phase = "published" /\ s.next \in {"submitted", "context", "tagged", "sent"}))
              /\ ~s.disposed
              /\ s' = [s EXCEPT !.disposed = TRUE, !.retired = TRUE,
                                 !.down = TRUE, !.guest = "gone"]
CanRenew == s.retired /\ ~s.disposed /\ ~s.flag
CommitRenewal == /\ s.phase = "renew"
                 /\ s' = [s EXCEPT !.phase = "result", !.renewed = CanRenew,
                               !.outputBeforeRenew = ~CanRenew \/ s.output # "none",
                               !.renewAfterFlag = CanRenew /\ s.flag,
                               !.renewAfterDispose = CanRenew /\ s.disposed]
\* loop/python_exec.clj:776-828: publish one envelope and clear the block owner.
Publish == /\ s.phase = "result"
           /\ s' = [s EXCEPT !.phase = "published",
                              !.outcome = IF s.expired THEN "timeout"
                                          ELSE IF ~s.awaitFailed /\ s.waiter = "ok" THEN "ok" ELSE "error"]
\* A new turn-loop block can be proposed after the old result. A later
\* cancellation does not recall a submission that already passed this gate.
SubmitNext == /\ FollowNext /\ s.phase = "published" /\ s.next = "none" /\ ~s.flag
              /\ s' = [s EXCEPT !.next = "submitted"]
\* loop/python_exec.clj:885-927; env.clj:829-867. Resolve the current slot or
\* refuse a retired one. A replacement is built on this separate entry.
ResolveNextContext == /\ s.next = "submitted"
                      /\ s' = IF s.disposed \/ (s.retired /\ ~s.renewed)
                               THEN [s EXCEPT !.next = "refused"]
                               ELSE [s EXCEPT !.next = "context",
                                               !.nextGeneration = IF s.renewed THEN 2 ELSE 1]
\* env.clj:2322-2345,1781-1787. The captured context can be closed
\* before the next host future passes the dispose check and tags its call.
TagNext == /\ s.next = "context"
           /\ s' = IF s.disposed
                    THEN [s EXCEPT !.next = "refused"]
                    ELSE [s EXCEPT !.next = "tagged", !.nextInvocation = 2,
                                    !.activeTag = IF s.nextGeneration = 1 THEN 2 ELSE @]
\* worker.clj:1252-1275; Worker.java:206-230,316-329. A dead worker
\* cannot accept this request. A later tag never reuses the first call ID.
NextWorkerDown == s.disposed \/ (s.nextGeneration = 1 /\ s.down)
SendNext == /\ s.next = "tagged"
            /\ s' = IF NextWorkerDown
                     THEN [s EXCEPT !.next = "refused"]
                     ELSE [s EXCEPT !.next = "sent"]
EnterNext == /\ s.next = "sent"
             /\ s' = IF NextWorkerDown
                      THEN [s EXCEPT !.next = "refused"]
                      ELSE [s EXCEPT !.next = "entered"]
NextInvocation == SubmitNext \/ ResolveNextContext \/ TagNext \/ SendNext \/ EnterNext

\* HostProgress changes phase on every step. Control deadlines do not need
\* a guest reply. No fairness is given to a park release or guest exit.
DeadlineProgress == CheckDeadline \/ ReadDeadline
HostProgress == ReadRegistration \/ Register \/ TakeResult \/ ThrowAwait \/ AfterAwaitStop \/ DisposeHook
                \/ ReadBeforeRetire \/ AfterWallStop \/ RecoverOutput \/ ReadRenewal \/ CommitRenewal \/ Publish
                \/ (\E k \in Paths : Snapshot(k) \/ SelectTarget(k) \/ Resolve(k, "deadline") \/ WatchIfNeeded(k)
                     \/ (~s.stop[k].target /\ Resolve(k, "false"))
                     \/ JoinWall \/ FinishStop(k) \/ WatchComplete(k) \/ WatchDeadline(k)
                     \/ (\E w \in BOOLEAN : Retire(k, w) \/ FinishRetire(k, w)))
CancelProgress == \E c \in Sources : SetFlag(c) \/ Drain(c)
Done == s.phase = "published" /\ UNCHANGED s
Next == HostProgress \/ DeadlineProgress \/ CancelProgress \/ Done
        \/ TagCall \/ RegisterReply \/ QueueWrite \/ SendCall \/ EnterGuest
        \/ ExitGuest \/ ReceiveFirstReply \/ UntagCall
        \/ (\E ok \in BOOLEAN : ReturnWaiter(ok))
        \/ Park \/ Unpark \/ DisposeEnv \/ NextInvocation
        \/ (\E c \in Sources : Stamp(c))
        \/ (\E k \in Paths, a \in {"true", "false", "error"} : Resolve(k, a))

Spec == Init /\ [][Next]_s /\ WF_s(HostProgress) /\ WF_s(DeadlineProgress)
          /\ WF_s(CancelProgress)

TypeOK == /\ s.phase \in {"register", "await", "await-error", "dispose", "before", "wall", "stdout",
                           "stdout-error", "decide", "renew", "result", "published"}
          /\ s.hook \in {"new", "read-open", "queued", "claimed", "started", "ran", "disposed"}
          /\ s.synchronous \in BOOLEAN /\ s.flag \in BOOLEAN /\ s.registryClosed \in BOOLEAN
          /\ s.cancel \in [Sources -> {"idle", "stamped", "flagged", "drained"}]
          /\ s.reason \in Sources \cup {"none"} /\ s.first \in Sources \cup {"none"}
          /\ s.park \in {"unused", "held", "spent"} /\ s.sample \in {"none", "unused", "spent"}
          /\ s.waiter \in {"queued", "running", "ok", "error", "cancelled"}
          /\ s.guest \in {"none", "tagged", "registered", "writing", "sent", "entered", "exited", "replied", "gone"}
          /\ s.stop \in [Paths -> [stage : {"idle", "select", "control", "retire", "owned", "answered", "finish", "joined", "returned"},
                                  watch : {"idle", "watching", "retire", "owned", "done"},
                                  snap : BOOLEAN, target : BOOLEAN, answer : {"none", "true", "false", "error", "deadline"}]]
          /\ s.claims \in 0..6 /\ s.activeTag \in 0..2 /\ s.nextInvocation \in {0, 2} /\ s.nextGeneration \in 0..2
          /\ s.output \in {"none", "future-or-partial", "partial"}
          /\ s.outcome \in {"none", "ok", "error", "timeout"}
          /\ s.next \in {"none", "submitted", "context", "tagged", "sent", "entered", "refused"}
          /\ \A bit \in {s.expired, s.retired, s.down, s.before, s.after, s.disposed,
                          s.renewed, s.renewAfterFlag, s.renewAfterDispose,
                          s.earlyWall, s.earlyWatch, s.callOpen, s.awaitFailed,
                          s.outputBeforeRenew, s.oldClearedNext} : bit \in BOOLEAN
FirstReason == /\ s.reason = s.first /\ (s.flag => s.reason # "none")
               /\ (s.reason = "none") = (\A c \in Sources : s.cancel[c] = "idle")
NoLostHook == (s.flag /\ s.hook = "queued" /\ ~WaiterDone) =>
              (\E c \in Sources : s.cancel[c] \in {"stamped", "flagged"})
OneRetireClaim == s.claims <= 1
NoParkedExpiry == ~s.earlyWall
NoFalseUnwind == ~s.earlyWatch
NoRenewWhenDisposed == ~s.renewAfterDispose
NoRenewWhenCancelled == ~s.renewAfterFlag
DrainBeforeRenew == s.outputBeforeRenew
NonCancelledTimeoutSafe == (s.outcome = "timeout" /\ ~s.flag) => ~MayRun
FreshNext == /\ s.next \in {"tagged", "sent", "entered"} => s.nextInvocation = 2
             /\ s.next = "entered" => s.outcome # "none"
                                      /\ (s.nextGeneration = 2) = s.renewed

NoOldClear == ~s.oldClearedNext
WallSettles == s.expired ~> s.outcome = "timeout"
WaiterSettles == WaiterDone ~> s.outcome # "none"
AwaitErrorSettles == s.awaitFailed ~> s.outcome = "error"
RetirementOwnerFinishes == \A k \in Paths :
    /\ (s.stop[k].stage = "owned") ~> (s.stop[k].stage # "owned")
    /\ (s.stop[k].watch = "owned") ~> (s.stop[k].watch # "owned")
StopSettles == \A k \in Paths : (s.stop[k].stage # "idle") ~>
              (s.stop[k].stage = "returned" /\ s.stop[k].watch \in {"idle", "done"})

\* Target for both adapters, after the host stops a timed-out block.
\* The first block writes live state but does not publish a checkpoint.
\* A second block in the same turn must see only the saved value.
SavedValues == {"v1", "v2"}
InitRollback == \E r \in GuestIds, saved \in SavedValues :
    s = [step |-> "running", pin |-> GuestPin(r, 1), format |-> GuestFormat(r),
         generation |-> 1, saved |-> saved, live |-> saved, seen |-> "none"]
WriteGuestState == /\ s.step = "running" /\ s.live = s.saved
                   /\ s' = [s EXCEPT !.live = "dirty"]
TimeOut == /\ s.step = "running"
           /\ s' = [s EXCEPT !.step = "timed-out"]
ResolveAfterTimeout(rollback) ==
    /\ s.step = "timed-out"
    /\ s' = [s EXCEPT !.step = "ready", !.generation = IF rollback THEN 2 ELSE @,
                      !.live = IF rollback THEN s.saved ELSE @]
EnterAfterTimeout == /\ s.step = "ready"
                     /\ s' = [s EXCEPT !.step = "entered", !.seen = s.live]
FinishRollback == s.step = "entered" /\ UNCHANGED s
RollbackWith(rollback) == WriteGuestState \/ TimeOut \/ ResolveAfterTimeout(rollback) \/
                          EnterAfterTimeout \/ FinishRollback
RollbackNext == RollbackWith(TRUE)
RollbackType == /\ s.pin \in {GuestPin(r, 1) : r \in GuestIds}
                /\ s.format = GuestFormat(s.pin[1]) /\ s.generation \in 1..2
                /\ s.step \in {"running", "timed-out", "ready", "entered"}
                /\ s.saved \in SavedValues /\ s.live \in (SavedValues \cup {"dirty"})
                /\ s.seen \in (SavedValues \cup {"none", "dirty"})
TimeoutRollsBack == s.step = "entered" => s.seen = s.saved
TimeoutReplacesContext == s.step = "entered" => s.generation = 2

\* Hang evidence uses the same rule for both guests. See loop/python_exec.clj,
\* python/worker.clj (retire-worker!), and runtime/babashka.clj (eval-block!).
\* An error that requires retirement and a Stop
\* with a confirmed unwind are planned stops. A timeout, failed control and an unconfirmed
\* unwind are "unanswered". Capture is bounded and can fail, but the host
\* tries it before the stop. The report is JSON, as the gateway report.
StopReasons == {"error", "cancel", "unanswered"}
InitEvidence == \E r \in GuestIds :
    s = [runtime |-> r, step |-> "running", reason |-> "none", report |-> "none"]
EndBlock(why) == /\ s.step = "running"
                 /\ s' = [s EXCEPT !.step = "stopping", !.reason = why]
\* worker/capture-hang-evidence!; the result is written, timed out or failed.
SaveEvidence(onlyUnanswered, format) ==
    /\ s.step = "stopping" /\ s.report = "none"
    /\ onlyUnanswered => s.reason = "unanswered"
    /\ \E result \in {format, "failed"} : s' = [s EXCEPT !.report = result]
\* close-context! or stop-worker! kills the process after the capture.
StopWorker(beforeStop) ==
    /\ s.step = "stopping"
    /\ beforeStop => (s.reason = "unanswered" => s.report # "none")
    /\ s' = [s EXCEPT !.step = "stopped"]
FinishEvidence == s.step = "stopped" /\ UNCHANGED s
EvidenceWith(onlyUnanswered, beforeStop, format) ==
    \/ \E why \in StopReasons : EndBlock(why)
    \/ SaveEvidence(onlyUnanswered, format)
    \/ StopWorker(beforeStop)
    \/ FinishEvidence
EvidenceNext == EvidenceWith(TRUE, TRUE, "json")
EvidenceType == /\ s.runtime \in GuestIds
                /\ s.step \in {"running", "stopping", "stopped"}
                /\ s.reason \in StopReasons \cup {"none"}
                /\ s.report \in {"none", "json", "edn", "failed"}
EvidenceOnlyWhenUnanswered == s.report # "none" => s.reason = "unanswered"
EvidenceBeforeStop == (s.step = "stopped" /\ s.reason = "unanswered") => s.report # "none"
EvidenceIsJson == s.report \in {"none", "json", "failed"}
====
