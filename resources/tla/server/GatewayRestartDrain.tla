---- MODULE GatewayRestartDrain ----
EXTENDS FiniteSets
CONSTANTS QueueWriteError, RejectQueueWriteError

\* One running turn and one late request, for two distinct SessionId values.
VARIABLES draining, oldAlive, oldListening, successor, parked, attempted, resumed,
          late, durableQueue, restoredQueue, badStart, badOwner, badOrder
vars == <<draining, oldAlive, oldListening, successor, parked, attempted, resumed,
          late, durableQueue, restoredQueue, badStart, badOwner, badOrder>>

Init ==
    /\ draining = FALSE /\ oldAlive = TRUE /\ oldListening = TRUE /\ successor = FALSE
    /\ parked = FALSE /\ attempted = FALSE /\ resumed = FALSE
    /\ late = "none" /\ durableQueue = FALSE /\ restoredQueue = FALSE
    /\ badStart = FALSE /\ badOwner = FALSE /\ badOrder = FALSE

StartDrain ==
    /\ ~draining
    /\ draining' = TRUE
    /\ UNCHANGED <<oldAlive, oldListening, successor, parked, attempted, resumed,
                   late, durableQueue, restoredQueue, badStart, badOwner, badOrder>>

Park ==
    /\ draining /\ oldListening /\ ~parked
    /\ parked' = TRUE
    /\ UNCHANGED <<draining, oldAlive, oldListening, successor, attempted, resumed,
                   late, durableQueue, restoredQueue, badStart, badOwner, badOrder>>

\* For this request the park is complete. There is no competing slot claim.
SubmitLate ==
    /\ parked /\ oldListening /\ late = "none"
    /\ late' = IF draining THEN "queued" ELSE "launched"
    /\ badStart' = (badStart \/ (draining /\ late' = "launched"))
    /\ UNCHANGED <<draining, oldAlive, oldListening, successor, parked, attempted, resumed,
                   durableQueue, restoredQueue, badOwner, badOrder>>

\* Queue sync runs before the handler answers. Reject a late request if its
\* queue write fails. The pre-fix case accepted it without a durable row.
Receipt ==
    /\ late = "queued" /\ oldListening
    /\ late' = IF QueueWriteError /\ RejectQueueWriteError THEN "rejected" ELSE "accepted"
    /\ durableQueue' = ~QueueWriteError
    /\ UNCHANGED <<draining, oldAlive, oldListening, successor, parked, attempted, resumed,
                   restoredQueue, badStart, badOwner, badOrder>>

CloseListener ==
    /\ oldListening /\ parked
    /\ oldListening' = FALSE
    /\ UNCHANGED <<draining, oldAlive, successor, parked, attempted, resumed,
                   late, durableQueue, restoredQueue, badStart, badOwner, badOrder>>

OldExit ==
    /\ ~oldListening /\ oldAlive
    /\ oldAlive' = FALSE
    /\ UNCHANGED <<draining, oldListening, successor, parked, attempted, resumed,
                   late, durableQueue, restoredQueue, badStart, badOwner, badOrder>>

StartSuccessor ==
    /\ ~oldListening /\ ~successor
    /\ successor' = TRUE
    /\ UNCHANGED <<draining, oldAlive, oldListening, parked, attempted, resumed,
                   late, durableQueue, restoredQueue, badStart, badOwner, badOrder>>

AttemptParked(ok) ==
    /\ successor /\ parked /\ ~attempted
    /\ ~oldAlive
    /\ attempted' = TRUE
    /\ resumed' = ok
    /\ badOwner' = (badOwner \/ oldAlive)
    /\ UNCHANGED <<draining, oldAlive, oldListening, successor, parked,
                   late, durableQueue, restoredQueue, badStart, badOrder>>

RestoreQueued ==
    /\ successor /\ ~oldAlive /\ durableQueue /\ ~restoredQueue
    /\ attempted
    /\ restoredQueue' = TRUE
    /\ badOrder' = (badOrder \/ ~attempted)
    /\ UNCHANGED <<draining, oldAlive, oldListening, successor, parked, attempted, resumed,
                   late, durableQueue, badStart, badOwner>>

Next ==
    \/ StartDrain \/ Park \/ SubmitLate \/ Receipt \/ CloseListener \/ OldExit
    \/ StartSuccessor \/ (\E ok \in BOOLEAN : AttemptParked(ok)) \/ RestoreQueued
    \/ UNCHANGED vars

TypeOK ==
    /\ late \in {"none", "queued", "launched", "accepted", "rejected"}
    /\ (resumed => attempted)
    /\ {draining, oldAlive, oldListening, successor, parked, attempted, resumed,
         durableQueue, restoredQueue, badStart, badOwner, badOrder} \subseteq BOOLEAN

NoStartDuringDrain == ~badStart
NoRestoreFromLiveOwner == ~badOwner
ParkedBeforeQueued == ~badOrder
AcceptedSurvivesExit == (~oldAlive /\ late = "accepted") => (durableQueue \/ restoredQueue)
====
