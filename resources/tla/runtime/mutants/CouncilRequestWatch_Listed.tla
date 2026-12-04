---- MODULE CouncilRequestWatch_Listed ----
EXTENDS Naturals
CONSTANTS Children, Watches
VARIABLE s
vars == <<s>>

\* One leader session and one leader turn. A watch is a council.changed Task of that turn.
\* The turn ends one time, with an answer or with a stop. Both run finish-turn!.
Kinds == {"end", "cancel"}
Init == s = [turn |-> "running", ended |-> "none", child |-> [c \in Children |-> "absent"],
             asking |-> {}, watch |-> [w \in Watches |-> "none"], value |-> [w \in Watches |-> "none"],
             recheck |-> {}, sweep |-> FALSE, rows |-> {}, bad |-> {}]

Active == {c \in Children : s.child[c] = "active"}
Pending == {w \in Watches : s.watch[w] = "pending"}
\* Settle each pending watch with state st and value v.
Close(st, v) == [watch |-> [w \in Watches |-> IF w \in Pending THEN st ELSE s.watch[w]],
                 value |-> [w \in Watches |-> IF w \in Pending THEN v ELSE s.value[w]]]

\* council.run. A child exists only while the leader turn runs.
Spawn(c) == /\ s.turn = "running" /\ s.child[c] = "absent"
            /\ s' = [s EXCEPT !.child[c] = "active"]

\* session/agents.clj:install-request!. A request settles every pending watch with a batch.
Ask(c) == /\ s.child[c] = "active" /\ c \notin s.asking
          /\ LET x == Close("done", "request")
             IN s' = [s EXCEPT !.asking = @ \cup {c}, !.watch = x.watch, !.value = x.value]
Answer(c) == /\ c \in s.asking
             /\ s' = [s EXCEPT !.asking = @ \ {c}]

\* gateway/state.clj:finish-turn! of the child. The idle check runs after the child row ends.
ChildEnd(c) == /\ s.child[c] = "active"
               /\ s' = [s EXCEPT !.child[c] = "ended", !.asking = @ \ {c}, !.sweep = TRUE]

\* session/agents.clj:settle-idle-watches!. It reads the children, then takes the pending watches.
SettleIdle == /\ s.sweep
              /\ LET x == Close("done", "empty")
                 IN s' = [s EXCEPT !.sweep = FALSE,
                                   !.watch = IF Active = {} THEN x.watch ELSE @,
                                   !.value = IF Active = {} THEN x.value ELSE @,
                                   !.bad = IF Active = {} /\ s.asking # {} /\ Pending # {}
                                           THEN @ \cup {"empty-with-request"} ELSE @]

\* session/agents.clj:watch-requests!. An open request settles the watch at once. Else it
\* waits, and a check of the children follows the registration. The row is not listed.
Register(w) == /\ s.turn = "running" /\ s.watch[w] = "none"
               /\ s' = [s EXCEPT !.watch[w] = IF s.asking # {} THEN "done" ELSE "pending",
                                 !.value[w] = IF s.asking # {} THEN "request" ELSE "none",
                                 !.recheck = IF s.asking # {} THEN @ ELSE @ \cup {w},
                                 !.rows = @ \cup {w}]
Recheck(w) == /\ w \in s.recheck
              /\ LET x == Close("done", "empty")
                 IN s' = [s EXCEPT !.recheck = @ \ {w},
                                   !.watch = IF Active = {} THEN x.watch ELSE @,
                                   !.value = IF Active = {} THEN x.value ELSE @,
                                   !.bad = IF Active = {} /\ s.asking # {} /\ Pending # {}
                                           THEN @ \cup {"empty-with-request"} ELSE @]

\* The guest cancels its own watch. The child continues.
GuestCancel(w) == /\ s.watch[w] = "pending"
                  /\ s' = [s EXCEPT !.watch[w] = "cancelled"]

\* gateway/state.clj:finish-turn! -> agents/end-request-watches!. An end and a stop are the same.
TurnEnd(k) == /\ s.turn = "running"
              /\ LET x == Close("cancelled", "none")
                 IN s' = [s EXCEPT !.turn = "idle", !.ended = k, !.watch = x.watch, !.value = x.value]

\* The work can stop at any point. Fairness covers only the code's own follow-up steps.
Idle == UNCHANGED vars

Next == \/ \E c \in Children : Spawn(c) \/ Ask(c) \/ Answer(c) \/ ChildEnd(c)
        \/ SettleIdle
        \/ \E w \in Watches : Register(w) \/ Recheck(w) \/ GuestCancel(w)
        \/ \E k \in Kinds : TurnEnd(k)
        \/ Idle

Spec == Init /\ [][Next]_vars
FairSpec == Spec /\ WF_vars(SettleIdle) /\ \A w \in Watches : WF_vars(Recheck(w))

TypeOK == /\ s.turn \in {"running", "idle"} /\ s.ended \in Kinds \cup {"none"}
          /\ s.child \in [Children -> {"absent", "active", "ended"}]
          /\ s.asking \subseteq Children /\ s.recheck \subseteq Watches /\ s.sweep \in BOOLEAN
          /\ s.watch \in [Watches -> {"none", "pending", "done", "cancelled"}]
          /\ s.value \in [Watches -> {"none", "request", "empty"}]
          /\ s.rows \subseteq Watches

\* After the turn ends, by an answer or by a stop, no watch waits.
NoWatchAfterTurn == s.turn = "idle" => Pending = {}
\* A client Task list never shows a watch.
NeverListed == s.rows = {}
\* An empty batch never hides an open request.
NoEmptyBatchWithRequest == "empty-with-request" \notin s.bad
\* A watch that waits forever has an active child forever after.
WaitsOnlyForActiveChild == \A w \in Watches : <>[](s.watch[w] = "pending") => <>[](Active # {})
====
