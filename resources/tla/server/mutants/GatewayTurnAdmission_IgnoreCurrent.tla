---- MODULE GatewayTurnAdmission_IgnoreCurrent ----
EXTENDS Naturals, FiniteSets
CONSTANTS SameClockTick, WallClockOrder

\* One SessionId. Submissions 1 and 2 have the same idempotency key.
Tickets == 1..3
Key(t) == IF t = 3 THEN 2 ELSE 1
Keys == {1, 2}
NoTurn == 0

VARIABLES rows, current, paused, cancelled, preCancel, dropSweep, cancelFloor, resumeKick, badStart, badCancel, used
vars == <<rows, current, paused, cancelled, preCancel, dropSweep, cancelFloor, resumeKick, badStart, badCancel, used>>

Init ==
    /\ rows = [t \in Tickets |-> "new"]
    /\ current = NoTurn
    /\ paused = FALSE
    /\ cancelled = FALSE
    /\ preCancel = {}
    /\ dropSweep = {}
    /\ cancelFloor = {}
    /\ resumeKick = FALSE
    /\ badStart = FALSE
    /\ badCancel = FALSE
    /\ used = {}

Recorded(k) == {t \in Tickets : Key(t) = k /\ rows[t] \notin {"new", "deleted"}}
Queued == {t \in Tickets : rows[t] = "queued"}
Running == {t \in Tickets : rows[t] = "running"}

Submit(t) ==
    /\ t \notin used
    /\ used' = used \cup {t}
    /\ IF Recorded(Key(t)) # {}
          THEN UNCHANGED <<rows, current, paused>>
          ELSE IF FALSE
                  THEN /\ rows' = [rows EXCEPT ![t] = "queued"]
                       /\ UNCHANGED <<current, paused>>
                  ELSE /\ rows' = [rows EXCEPT ![t] = "running"]
                       /\ current' = t
                       /\ paused' = FALSE
    /\ UNCHANGED <<cancelled, preCancel, dropSweep, cancelFloor, resumeKick, badStart, badCancel>>

\* This set represents the queue rows in epochs earlier than the stop mark.
\* WallClockOrder injects the old failure when the clock stamps match.
StoppedBacklog == IF WallClockOrder /\ SameClockTick THEN {} ELSE Queued

Cancel(k) ==
    /\ current # NoTurn
    /\ ~cancelled
    /\ k = Key(current)
    /\ cancelled' = TRUE
    /\ preCancel' = Queued
    /\ dropSweep' = StoppedBacklog
    /\ cancelFloor' = StoppedBacklog
    /\ UNCHANGED resumeKick
    /\ badCancel' = (badCancel \/ k # Key(current))
    /\ UNCHANGED <<rows, current, paused, badStart, used>>

Sweep ==
    /\ cancelled
    /\ rows' = [t \in Tickets |-> IF t \in (dropSweep \cap Queued) THEN "deleted" ELSE rows[t]]
    /\ UNCHANGED <<current, paused, cancelled, preCancel, dropSweep, cancelFloor, resumeKick, badStart, badCancel, used>>

\* For a cancelled turn, include the terminal path's second sweep in Finish.
Finish(outcome) ==
    /\ current # NoTurn
    /\ (~cancelled \/ outcome = "cancelled")
    /\ (cancelled \/ outcome # "cancelled")
    /\ rows' = [t \in Tickets |-> IF t = current THEN outcome
                                  ELSE IF cancelled /\ t \in (dropSweep \cap Queued) THEN "deleted" ELSE rows[t]]
    /\ current' = NoTurn
    /\ cancelled' = FALSE
    /\ paused' = (outcome = "failed" /\ Queued # {})
    /\ UNCHANGED <<preCancel, dropSweep, cancelFloor, resumeKick, badStart, badCancel, used>>

ExplicitResume ==
    /\ paused' = FALSE
    /\ preCancel' = {}
    /\ cancelFloor' = {}
    /\ resumeKick' = (resumeKick \/ paused)
    /\ UNCHANGED <<rows, current, cancelled, dropSweep, badStart, badCancel, used>>

StartQueued(t, force) ==
    /\ rows[t] = "queued"
    /\ current = NoTurn
    /\ ~paused
    /\ (force \/ t \notin cancelFloor)
    /\ rows' = [rows EXCEPT ![t] = "running"]
    /\ current' = t
    /\ (~force \/ resumeKick)
    /\ resumeKick' = (resumeKick /\ ~force)
    /\ badStart' = (badStart \/ paused \/ (~force /\ t \in preCancel))
    /\ UNCHANGED <<paused, cancelled, preCancel, dropSweep, cancelFloor, badCancel, used>>

\* A kick can find a busy slot or no eligible queued turn.
ConsumeResumeKick ==
    /\ resumeKick /\ (current # NoTurn \/ paused \/ Queued = {})
    /\ resumeKick' = FALSE
    /\ UNCHANGED <<rows, current, paused, cancelled, preCancel, dropSweep, cancelFloor,
                   badStart, badCancel, used>>

Next ==
    \/ \E t \in Tickets : Submit(t) \/ StartQueued(t, FALSE) \/ StartQueued(t, TRUE)
    \/ \E k \in Keys : Cancel(k)
    \/ \E outcome \in {"done", "failed", "cancelled"} : Finish(outcome)
    \/ Sweep \/ ExplicitResume \/ ConsumeResumeKick
    \/ UNCHANGED vars

TypeOK ==
    /\ rows \in [Tickets -> {"new", "queued", "running", "done", "failed", "cancelled", "deleted"}]
    /\ current \in Tickets \cup {NoTurn}
    /\ paused \in BOOLEAN /\ cancelled \in BOOLEAN
    /\ preCancel \subseteq Tickets /\ dropSweep \subseteq Tickets /\ cancelFloor \subseteq Tickets /\ resumeKick \in BOOLEAN /\ used \subseteq Tickets
    /\ badStart \in BOOLEAN /\ badCancel \in BOOLEAN

OneRunning == Running = (IF current = NoTurn THEN {} ELSE {current})
IdempotentKey == \A k \in Keys : Cardinality(Recorded(k)) <= 1
OwnerCancel == ~badCancel
NoAutoStartHeld == ~badStart
====
