---- MODULE HostTaskSettlement ----
EXTENDS Naturals
CONSTANTS MaxOwners, MaxWaiters, AllowCrash, RepairOnStart
CONSTANTS AllowWorkerDeath, CompetingTask, InjectStaleStartReceipt
VARIABLE s
vars == <<s>>

\* SessionId owns Tasks. WorkerGeneration gates a sweep; an InvocationId just owns its wait.
\* One saved session and one Task per owner. A foreign lookup names that Task from another session.
OldOwners == 1..MaxOwners
Fresh == MaxOwners + 1
Owners == IF CompetingTask THEN 1..Fresh ELSE OldOwners
Waiters == 1..MaxWaiters
End == {"done", "failed", "cancelled"}
Rows == End \cup {"absent", "running"}
Empty == [row |-> "absent", claim |-> "none", manual |-> FALSE,
          interrupt |-> "none", wait |-> {}, released |-> {}, view |-> "none",
          hold |-> "none", activity |-> "none", block |-> "open",
          journal |-> "absent", queued |-> "none", ended |-> 0, release |-> 0,
          startLost |-> FALSE, startIntent |-> FALSE, pendingStartReceipt |-> FALSE, pendingEndReceipt |-> FALSE, startReceipt |-> FALSE, unfinishedStart |-> FALSE, needsEnd |-> "none", intent |-> "none", intentAtCrash |-> "none",
          dead |-> FALSE, swept |-> FALSE, cleanup |-> FALSE, captured |-> {},
          repair |-> "none", replay |-> "none", staged |-> "none", endReceipt |-> FALSE, activityChecked |-> FALSE,
          retried |-> FALSE, appends |-> 0]
Init == s = [owner |-> 1, mode |-> "up", crashed |-> FALSE,
             staleSweep |-> FALSE, foreignRead |-> FALSE, detachKilled |-> FALSE, recovered |-> FALSE, badRepair |-> FALSE, wrongKey |-> FALSE, staleReceipt |-> FALSE,
             task |-> [o \in Owners |-> Empty]]
Live == s.mode = "up"
T == s.task[s.owner]
DeadGatewayOwner(o) == s.crashed /\ o \in OldOwners
\* Task keys model distinct numbers in one persisted session. Fresh has a new number.

\* task.clj:222-243; sqlite/core.clj:9008-9023. The intent precedes the in-memory row.
\* An unlisted Task (listed? false: a council.changed watch) has no client row and no intent.
\* It ends with its turn (CouncilRequestWatch), so this model does not include it.
\* Hold registration and work admission are merged here; no work has started yet.
Start(manual) == /\ Live /\ (s.owner # Fresh \/ ~manual) /\ T.row = "absent" /\ ~T.dead /\ ~DeadGatewayOwner(s.owner)
                 /\ s' = [s EXCEPT !.task[s.owner] =
                           [T EXCEPT !.row = "running", !.manual = manual, !.startIntent = TRUE,
                             !.hold = IF manual THEN "none" ELSE "owned",
                             !.view = "open"]]

\* task.clj:28-34,95-101,248; gateway/state.clj:9592-9596.
\* FIFO outbox; local state and durable publication are not one commit.
PublishStart(o) == /\ Live /\ s.task[o].row # "absent" /\ s.task[o].journal = "absent"
                  /\ s' = [s EXCEPT !.task[o].journal = "running", !.task[o].pendingStartReceipt = TRUE]
ReceiveStart(o) == /\ Live /\ s.task[o].pendingStartReceipt
                   /\ s' = [s EXCEPT !.task[o].pendingStartReceipt = FALSE,
                                      !.task[o].startReceipt = (@ \/ s.task[o].startIntent),
                                      !.staleReceipt = @ \/ DeadGatewayOwner(o)]
PublishEnd(o) == /\ Live /\ s.task[o].queued \in End /\ s.task[o].journal = "running"
                /\ s' = [s EXCEPT !.task[o].journal = s.task[o].queued,
                                  !.task[o].queued = "none", !.task[o].pendingEndReceipt = TRUE,
                                  !.task[o].appends = @ + 1]
ReceiveEnd(o) == /\ Live
                 /\ (s.task[o].pendingEndReceipt \/ s.task[o].queued \in End)
                 /\ s.task[o].journal \in End
                 /\ s.task[o].startIntent /\ s.task[o].staged \in End
                 /\ s' = [s EXCEPT !.task[o].startIntent = FALSE, !.task[o].intent = "none",
                                    !.task[o].pendingEndReceipt = FALSE, !.task[o].endReceipt = TRUE]

\* loop/python_exec.clj:546-549,651-654,788-789,816-817; activity/block.clj:170-195,214-230.
ActivityStart == /\ Live /\ T.hold = "owned" /\ T.activity = "none" /\ T.row = "running"
                 /\ s' = [s EXCEPT !.task[s.owner].activity = "running"]
BlockEnd == /\ Live /\ s.owner # Fresh /\ T.row = "running" /\ T.block = "open"
            /\ s' = [s EXCEPT !.task[s.owner].block = "ended"]

\* python/host.clj:282-292,323-339; task.clj:44-48,251-257,454-493,570-579.
Await(w) == /\ Live /\ s.owner # Fresh /\ T.row = "running" /\ T.block = "open"
            /\ w \notin (T.wait \cup T.released)
            /\ s' = [s EXCEPT !.task[s.owner].wait = @ \cup {w}]
Leave(w) == /\ Live /\ w \in T.wait
            /\ LET rowAfter == IF T.row = "running" THEN T.row ELSE "cancelled"
               IN s' = [s EXCEPT !.task[s.owner].wait = @ \ {w},
                              !.task[s.owner].released = @ \cup {w},
                              !.task[s.owner].row = rowAfter,
                              !.detachKilled = @ \/ rowAfter # T.row]
Probe(foreign) == /\ Live /\ s.owner # Fresh /\ T.row # "absent"
                  /\ LET returnsRow == ~foreign
                     IN s' = [s EXCEPT !.foreignRead = @ \/ (foreign /\ returnsRow)]

\* task.clj:384-411. A request reserves cancellation; the callback runs outside the lock.
Cancel == /\ Live /\ s.owner # Fresh /\ T.row = "running" /\ T.claim = "none" /\ T.interrupt = "none"
          /\ s' = [s EXCEPT !.task[s.owner].interrupt = "pending"]
InterruptReturns == /\ Live /\ T.interrupt = "pending"
                    /\ s' = [s EXCEPT !.task[s.owner].interrupt = "returned"]

\* task.clj:149-173,282-289. Ticket and closing flag protect the claim. Use ordinary
\* manual settlement here: if interrupted, it waits for the interrupt callback.
Claim(o, outcome) == /\ Live /\ s.owner # Fresh /\ o = s.owner /\ s.task[o].row = "running"
                     /\ s.task[o].claim = "none"
                     /\ s' = [s EXCEPT !.task[o].claim =
                                 IF T.manual /\ T.interrupt # "none" THEN "cancelled" ELSE outcome]

\* task.clj:143-147,173-178; activity/block.clj:142-168. Close the captured view and release Activity.
Release(o) == /\ Live /\ s.task[o].claim \in End /\ s.task[o].view = "open"
              /\ (s.task[o].interrupt # "pending" \/ ~s.task[o].manual)
              /\ s' = [s EXCEPT !.task[o].view = "closed",
                                 !.task[o].release = @ + 1,
                                 !.task[o].hold = IF @ = "owned" THEN "queued" ELSE @]

\* activity/block.clj:124-126,145-168. Dispatch is asynchronous: it can run after task.ended.
DispatchRelease(o) == /\ Live /\ s.task[o].hold = "queued"
                      /\ s' = [s EXCEPT !.task[o].hold = "none",
                                         !.task[o].activity = IF @ = "running" THEN "ended" ELSE @]

\* task.clj:179-195. Stage the end before changing the local row.
StoreEndIntent(o) == /\ Live /\ o = s.owner /\ T.row = "running"
                     /\ T.claim \in End /\ T.view = "closed" /\ T.staged = "none"
                     /\ s' = [s EXCEPT !.task[o].intent = T.claim, !.task[o].staged = T.claim]

\* task.clj:179-196. The lock makes waiter release and row settlement non-interleaving.
CommitEnd(o) == /\ Live /\ o = s.owner /\ s.task[o].claim \in End
                /\ s.task[o].row = "running" /\ s.task[o].view = "closed"
                /\ T.staged = T.claim
                /\ s' = [s EXCEPT !.task[o].row = T.claim, !.task[o].queued = T.claim,
                                  !.task[o].wait = {}, !.task[o].released = @ \cup T.wait,
                                  !.task[o].ended = @ + 1]

\* python/worker.clj:1227-1242; task.clj:597-629. Death, sweep, release, and
\* replacement are separate. A stale exit notification cannot sweep the live successor.
WorkerDeath == /\ AllowWorkerDeath /\ Live /\ ~T.dead /\ ~DeadGatewayOwner(s.owner)
               /\ s' = [s EXCEPT !.task[s.owner].dead = TRUE]
Sweep(checkOwner) == /\ Live /\ ~DeadGatewayOwner(s.owner)
                     /\ s.task[checkOwner].dead /\ (~T.swept \/ checkOwner # s.owner)
                     /\ checkOwner = s.owner
                     /\ (T.row # "running" \/ T.staged = "none")
                     /\ LET outcome == "cancelled"
                        IN s' = [s EXCEPT !.staleSweep = @ \/ (checkOwner # s.owner /\ T.row = "running"),
                            !.task[s.owner] = IF T.row # "running" THEN [T EXCEPT !.swept = TRUE] ELSE
                              [T EXCEPT !.row = outcome, !.queued = outcome, !.swept = TRUE,
                               !.ended = @ + 1, !.intent = outcome, !.staged = outcome,
                               !.wait = {}, !.captured = T.wait, !.cleanup = TRUE]]
SweepCleanup(o) == /\ Live /\ s.task[o].cleanup
                   /\ s' = [s EXCEPT !.task[o] = LET old == s.task[o] IN
                         [old EXCEPT !.cleanup = FALSE, !.captured = {},
                          !.released = @ \cup old.captured,
                          !.view = IF old.claim = "none" THEN "closed" ELSE @,
                          !.release = IF old.claim = "none" THEN @ + 1 ELSE @,
                          !.hold = IF old.claim = "none" /\ @ = "owned" THEN "queued" ELSE @]]
ReplaceWorker == /\ Live /\ s.owner < MaxOwners /\ T.swept /\ ~s.crashed
                 /\ s' = [s EXCEPT !.owner = @ + 1]

\* task.clj:8-13,28-34,95-101; process death drops both registry and publication jobs.
\* SQLite Activity and previously delivered journal events survive.
Crash == /\ AllowCrash /\ Live /\ ~s.crashed
         /\ s' = [s EXCEPT !.mode = "down", !.crashed = TRUE,
                !.task = [o \in Owners |-> LET old == s.task[o]
                  IN [old EXCEPT !.row = "absent", !.queued = "none", !.claim = "none",
                    !.interrupt = "none", !.wait = {}, !.hold = "none", !.view = "none",
                    !.cleanup = FALSE, !.captured = {},
                    !.pendingEndReceipt = FALSE, !.pendingStartReceipt = (InjectStaleStartReceipt /\ old.pendingStartReceipt),
                    !.startLost = old.row # "absent", !.intentAtCrash = old.staged,
                    !.unfinishedStart = old.journal = "running" /\ old.row = "running" /\ old.intent = "none",
                    !.needsEnd = IF old.journal = "running" /\ old.row \in End THEN old.row ELSE "none"]]]

\* gateway/server.clj:2530-2542. Reconcile dead owners on startup.
StartGateway == /\ s.mode = "down"
                /\ s' = [s EXCEPT !.mode = "up", !.recovered = ~RepairOnStart,
                        !.owner = IF CompetingTask THEN Fresh ELSE @]

\* gateway/state.clj:7342-7349,7369-7390. Repair the durable intent of a dead owner.
PlanRepairWithMatch(o, key) == /\ RepairOnStart /\ Live /\ s.crashed /\ s.task[o].repair = "none"
                 /\ DeadGatewayOwner(o)
                 /\ key = o
                 /\ LET old == s.task[o]
                        outcome == IF old.intent \in End THEN old.intent ELSE
                                      IF old.startIntent /\ (old.startReceipt \/ s.task[key].journal = "running")
                                      THEN "cancelled" ELSE "none"
                    IN s' = [s EXCEPT !.task[o].repair = "planned", !.task[o].replay = outcome,
                                      !.badRepair = @ \/ ~DeadGatewayOwner(o),
                                       !.wrongKey = @ \/ (old.startIntent /\ ~old.startReceipt
                                                      /\ old.intent = "none" /\ s.task[key].journal = "running" /\ key # o)]
PlanRepair(o) == \E key \in Owners : PlanRepairWithMatch(o, key)
RepairActivity(o) == /\ Live /\ s.task[o].repair # "none" /\ ~s.task[o].activityChecked
                     /\ s' = [s EXCEPT !.task[o].activityChecked = TRUE,
                                       !.task[o].activity = IF @ = "running" THEN "ended" ELSE @]
ReplayEnd(o) == /\ Live /\ s.task[o].repair = "planned"
                /\ LET outcome == s.task[o].replay
                       write == outcome \in End /\ s.task[o].journal \notin End
                   IN s' = [s EXCEPT !.task[o].repair = "appended",
                                     !.task[o].journal = IF write THEN outcome ELSE @,
                                     !.task[o].appends = IF write THEN @ + 1 ELSE @]

\* One lost reply retries the same append, not a second settlement.
LoseAck(o) == /\ Live /\ s.task[o].repair = "appended" /\ ~s.task[o].retried /\ s.task[o].replay \in End
              /\ s' = [s EXCEPT !.task[o].retried = TRUE, !.task[o].repair = "planned"]
Ack(o) == /\ Live /\ s.task[o].repair = "appended"
          /\ s' = [s EXCEPT !.task[o].repair = "done", !.task[o].startIntent = FALSE,
                             !.task[o].intent = "none", !.task[o].endReceipt = (@ \/ s.task[o].journal \in End)]
FinishRecovery == /\ RepairOnStart /\ Live /\ s.crashed /\ ~s.recovered
                  /\ \A o \in OldOwners : s.task[o].repair = "done" /\ s.task[o].activityChecked
                  /\ s' = [s EXCEPT !.recovered = TRUE]

Idle == UNCHANGED vars
Next == \/ \E manual \in BOOLEAN : Start(manual)
        \/ \E o \in Owners : PublishStart(o) \/ ReceiveStart(o) \/ PublishEnd(o) \/ ReceiveEnd(o) \/ Release(o) \/ DispatchRelease(o) \/ CommitEnd(o)
                               \/ Sweep(o) \/ SweepCleanup(o) \/ StoreEndIntent(o)
                               \/ PlanRepair(o) \/ RepairActivity(o) \/ ReplayEnd(o) \/ LoseAck(o) \/ Ack(o)
                               \/ \E result \in {"done", "failed"} : Claim(o, result)
        \/ \E w \in Waiters : Await(w) \/ Leave(w)
        \/ \E foreign \in BOOLEAN : Probe(foreign)
        \/ BlockEnd \/ ActivityStart \/ Cancel \/ InterruptReturns \/ WorkerDeath \/ ReplaceWorker
        \/ Crash \/ StartGateway \/ FinishRecovery \/ Idle
Spec == Init /\ [][Next]_vars
FairSpec == Spec /\ \A o \in Owners :
  /\ WF_vars(PublishStart(o)) /\ WF_vars(PublishEnd(o)) /\ WF_vars(ReceiveEnd(o)) /\ WF_vars(DispatchRelease(o)) /\ WF_vars(SweepCleanup(o))

TypeOK == /\ s.owner \in Owners /\ s.mode \in {"up", "down"}
          /\ s.crashed \in BOOLEAN /\ s.staleSweep \in BOOLEAN /\ s.foreignRead \in BOOLEAN
          /\ s.detachKilled \in BOOLEAN /\ s.recovered \in BOOLEAN
          /\ s.badRepair \in BOOLEAN /\ s.wrongKey \in BOOLEAN
          /\ \A o \in Owners : LET t == s.task[o] IN
             /\ t.row \in Rows /\ t.journal \in Rows
             /\ t.claim \in End \cup {"none"} /\ t.queued \in End \cup {"none"}
             /\ t.manual \in BOOLEAN /\ t.startLost \in BOOLEAN /\ t.startIntent \in BOOLEAN
             /\ t.needsEnd \in End \cup {"none"} /\ t.intent \in End \cup {"none"}
             /\ t.intentAtCrash \in End \cup {"none"} /\ t.staged \in End \cup {"none"}
             /\ t.endReceipt \in BOOLEAN
             /\ t.interrupt \in {"none", "pending", "returned"}
             /\ t.wait \subseteq Waiters /\ t.released \subseteq Waiters
             /\ t.view \in {"none", "open", "closed"} /\ t.hold \in {"none", "owned", "queued"}
             /\ t.activity \in {"none", "running", "ended"} /\ t.block \in {"open", "ended"}
             /\ t.ended \in 0..2 /\ t.release \in 0..2 /\ t.appends \in 0..2
             /\ t.dead \in BOOLEAN /\ t.swept \in BOOLEAN /\ t.cleanup \in BOOLEAN
             /\ t.captured \subseteq Waiters /\ t.retried \in BOOLEAN /\ t.activityChecked \in BOOLEAN
             /\ t.pendingStartReceipt \in BOOLEAN /\ t.pendingEndReceipt \in BOOLEAN /\ t.startReceipt \in BOOLEAN /\ t.unfinishedStart \in BOOLEAN /\ t.replay \in End \cup {"none"}
             /\ t.repair \in {"none", "planned", "appended", "done"}
OneEnd == \A o \in Owners : s.task[o].ended <= 1
OneRelease == \A o \in Owners : s.task[o].release <= 1
TerminalUnblocks == \A o \in Owners : s.task[o].row \in End => s.task[o].wait = {}
ReplacementSlice == \A o \in Owners : s.task[o].row = "absent" \/ s.task[o].manual
OldSweepCannotStopNew == ~s.staleSweep
SessionScoped == ~s.foreignRead
DetachKeepsTask == ~s.detachKilled
ManualInterruptBeforeCommit == \A o \in Owners : LET t == s.task[o] IN
  (t.manual /\ ~t.swept /\ t.claim \in End /\ t.row = t.claim /\ o = s.owner) => t.interrupt # "pending"
RecoveredTerminal == s.recovered => \A o \in OldOwners :
  s.task[o].needsEnd \in End => s.task[o].journal = s.task[o].needsEnd
RecoveredActivity == s.recovered => \A o \in OldOwners :
  s.task[o].startLost /\ s.task[o].block = "ended" => s.task[o].activity # "running"
InterruptedStartRepaired == s.recovered => \A o \in OldOwners :
  s.task[o].unfinishedStart => s.task[o].journal = "cancelled"
AllDeadActivityClosed == s.recovered => \A o \in OldOwners : s.task[o].activity # "running"
IntentSurvives == s.recovered => \A o \in OldOwners :
  s.task[o].intentAtCrash \in End => s.task[o].journal = s.task[o].intentAtCrash
OnePublishedEnd == \A o \in Owners : s.task[o].appends <= 1
DeadOwnerOnly == ~s.badRepair
StableRepairIdentity == ~s.wrongKey
NoStalePublisherReceipt == ~s.staleReceipt
EndReceiptClearsIntent == \A o \in Owners : s.task[o].endReceipt =>
                             ~s.task[o].startIntent /\ s.task[o].intent = "none"
EndReceiptFollowsPublication == \A o \in Owners :
   (s.task[o].endReceipt /\ s.task[o].staged \in End) => s.task[o].journal \in End
RecoverySpec == Spec /\ WF_vars(FinishRecovery) /\ \A o \in OldOwners :
  /\ WF_vars(PlanRepair(o)) /\ WF_vars(RepairActivity(o)) /\ WF_vars(ReplayEnd(o)) /\ WF_vars(Ack(o))
RecoverySettles == (s.crashed /\ Live) ~> s.recovered
DrainsNormalReceipt == \A o \in Owners :
  (s.task[o].journal \in End /\ s.task[o].staged \in End) ~> s.task[o].endReceipt
DrainsSweep == \A o \in Owners : s.task[o].cleanup ~> ~s.task[o].cleanup
DrainsEnd == \A o \in Owners : (s.task[o].queued \in End) ~> (s.task[o].journal \in End)
DrainsActivity == \A o \in Owners : (s.task[o].hold = "queued") ~> (s.task[o].hold = "none")

\* A separate slice bounds shell ownership without multiplying the journal state space.
\* One alias per shell, two original invocations, and one replacement worker.
Shells == {"prior", "failed", "foreign"}
LocalShells == Shells \ {"foreign"}
ShellInit == s = [phase |-> "prior", live |-> {"foreign"},
                  before |-> {}, stopped |-> {}, waits |-> {}, lateTask |-> FALSE,
                  keptPrior |-> TRUE, stoppedFailed |-> TRUE]
LateTask == /\ s.phase = "retired"
            /\ s.phase = "failed"
            /\ s' = [s EXCEPT !.lateTask = TRUE]
OpenBlock == /\ s.phase = "prior"
             /\ s' = [s EXCEPT !.phase = "failed", !.before = s.live \cap LocalShells]
StartShell(shell) == /\ s.phase = shell /\ shell \notin (s.live \cup s.stopped)
                     /\ s' = [s EXCEPT !.live = @ \cup {shell}]
AwaitShell(shell) == /\ s.phase = "failed" /\ shell \in s.live \cap LocalShells
                     /\ s' = [s EXCEPT !.waits = @ \cup {shell}]
StopShell(shell) == /\ shell \in s.live \cap LocalShells
                    /\ s' = [s EXCEPT !.live = @ \ {shell}, !.stopped = @ \cup {shell},
                                       !.waits = @ \ {shell}]
RetireShells == /\ s.phase = "failed"
                /\ LET kept == s.live \cap s.before
                       stopped == (s.live \cap LocalShells) \ kept
                   IN s' = [s EXCEPT !.phase = "retired", !.live = @ \ stopped,
                                    !.stopped = @ \cup stopped, !.waits = {},
                                    !.keptPrior = s.live \cap s.before \subseteq kept,
                                    !.stoppedFailed = (s.live \cap LocalShells) \ s.before \subseteq stopped]
ReplaceShellWorker == /\ s.phase = "retired"
                      /\ s' = [s EXCEPT !.phase = "replacement"]
\* Re-attach starts a new wait; it does not transfer a wait from the old worker.
AttachShell(shell) == /\ s.phase = "replacement" /\ shell \in s.live \cap LocalShells
                     /\ s' = [s EXCEPT !.waits = @ \cup {shell}]
DisposeShells == /\ s.phase # "disposed"
                 /\ LET stopped == s.live \cap LocalShells
                    IN s' = [s EXCEPT !.phase = "disposed", !.live = @ \ stopped,
                                     !.stopped = @ \cup stopped, !.waits = {}]
ShellNext == \/ LateTask \/ OpenBlock \/ RetireShells \/ ReplaceShellWorker \/ DisposeShells
             \/ Idle \/ \E shell \in LocalShells : StartShell(shell) \/ AwaitShell(shell)
                                          \/ StopShell(shell) \/ AttachShell(shell)
ShellSpec == ShellInit /\ [][ShellNext]_vars
PlannedRetireKeepsPriorShell == s.keptPrior
FailedInvocationShellStopped == s.stoppedFailed
DisposeStopsShells == s.phase = "disposed" => s.live \cap LocalShells = {}
OldWorkerWaitsReleased == s.phase = "retired" => s.waits = {}
ShellSessionScoped == "foreign" \in s.live
NoLateTask == ~s.lateTask
ShellNoResurrection == s.live \cap s.stopped = {}
====
