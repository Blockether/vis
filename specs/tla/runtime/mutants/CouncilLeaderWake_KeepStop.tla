---- MODULE CouncilLeaderWake_KeepStop ----
\* Mutant: note-stop! does not clear the stop when a later turn ends.
EXTENDS Naturals
CONSTANTS MaxStarts, MaxPings, MaxRestarts
VARIABLE s
vars == <<s>>

\* One root session that Council can wake. See CouncilLeaderWake.md. A managed subagent
\* follows its team rule and is not in this model.
Ends == {"completed", "failed", "rate_limited", "cancelled"}
Init == s = [turn |-> "idle", by |-> "none", reg |-> "unknown", store |-> "none", hold |-> FALSE,
             held |-> 0, stopped |-> FALSE, starts |-> 0, pings |-> 0, restarts |-> 0, bad |-> {}]

\* gateway/state.clj:stopped?. The registry knows each turn end of this process. Without a
\* record, the store gives the status of the latest turn.
Stopped == IF s.reg = "unknown" THEN s.store = "cancelled" ELSE s.reg = "stopped"
\* gateway/state.clj:council-wake-eligible?.
Eligible == s.turn = "idle" /\ ~Stopped

\* gateway/state.clj:submit-turn!. The person starts a turn. Each turn start takes the held
\* entries (release-held-wakes!).
UserStart == /\ s.turn = "idle" /\ s.starts < MaxStarts
             /\ s' = [s EXCEPT !.turn = "running", !.by = "person", !.held = 0, !.starts = @ + 1]

\* gateway/state.clj:finish-turn!, note-rate-limit! and note-stop!. The notes and the stored
\* status precede the idle registry state. Any end other than a stop clears the stop.
End(e) == /\ s.turn = "running"
          /\ s' = [s EXCEPT !.turn = "idle", !.by = "none", !.store = e,
                            !.reg = IF e = "cancelled" THEN "stopped" ELSE @,
                            !.hold = (e = "rate_limited"), !.stopped = (e = "cancelled")]

\* council/core.clj:dispatch-wake! -> gateway/state.clj:council-wake!. While a hold lasts, the
\* entry is held. A refused entry loses its dispatch mark and stays in its thread.
Ping == /\ s.pings < MaxPings /\ s.turn = "idle"
        /\ s' = [s EXCEPT !.pings = @ + 1,
                          !.held = IF Eligible /\ s.hold THEN @ + 1
                                   ELSE IF Eligible THEN 0 ELSE @,
                          !.turn = IF Eligible /\ ~s.hold THEN "running" ELSE @,
                          !.by = IF Eligible /\ ~s.hold THEN "council" ELSE @,
                          !.bad = @ \cup (IF Eligible /\ ~s.hold /\ s.stopped THEN {"stopped-woken"}
                                          ELSE {})
                                    \cup (IF ~Eligible /\ ~s.stopped THEN {"live-refused"} ELSE {})]

\* gateway/state.clj:release-held-wakes!, wake-held! and restore-held-wakes!. The hold ends, or a
\* new gateway restores the held marks; the held entries go to council-wake! again.
Release == /\ (s.hold \/ s.held > 0) /\ s.turn = "idle"
           /\ s' = [s EXCEPT !.hold = FALSE, !.held = 0,
                             !.turn = IF s.held > 0 /\ Eligible THEN "running" ELSE @,
                             !.by = IF s.held > 0 /\ Eligible THEN "council" ELSE @,
                             !.bad = IF s.held > 0 /\ Eligible /\ s.stopped
                                     THEN @ \cup {"stopped-woken"} ELSE @]

\* A gateway restart empties the registry and the in-memory hold. The store keeps the latest
\* turn status and the held marks (persistance/sqlite/core.clj:db-council-held).
Restart == /\ s.turn = "idle" /\ s.restarts < MaxRestarts
           /\ s' = [s EXCEPT !.reg = "unknown", !.restarts = @ + 1, !.hold = FALSE]

\* The bounds are spent and nothing is pending.
Done == /\ s.turn = "idle" /\ ~s.hold /\ s.held = 0 /\ s.starts = MaxStarts /\ s.pings = MaxPings
        /\ UNCHANGED vars

Next == UserStart \/ (\E e \in Ends : End(e)) \/ Ping \/ Release \/ Restart \/ Done
Spec == Init /\ [][Next]_vars

TypeOK == /\ s.turn \in {"idle", "running"} /\ s.by \in {"none", "person", "council"}
          /\ s.reg \in {"unknown", "stopped", "clear"} /\ s.store \in Ends \cup {"none"}
          /\ s.held \in 0..MaxPings /\ s.bad \subseteq {"stopped-woken", "live-refused"}
\* A stop keeps the session idle until the person starts a turn, also across a restart.
NoWakeAfterStop == "stopped-woken" \notin s.bad
\* An idle session that no stop ended takes a ping: it starts a turn or the hold keeps it.
NoRefuseLive == "live-refused" \notin s.bad
====
