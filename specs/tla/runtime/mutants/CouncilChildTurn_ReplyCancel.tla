---- MODULE CouncilChildTurn_ReplyCancel ----
EXTENDS Naturals
CONSTANTS MaxAttempts, MaxBudget, MaxWakes, SplitBudgetWrite, FenceBudgetWrite, SplitLeaderRead, FenceLeaderRead
CONSTANTS MaxLeaderRuns, AttemptFence, LeaderRunFence
VARIABLE s
vars == <<s>>

\* The leader run key is observed here; SessionTurnRuntime owns the ordinary turn slot.
\* One active parent, one managed child, one spawn key. The attempt index is a model label.
Terminal == {"completed", "failed", "cancelled", "budget_limited"}
Phases == Terminal \cup {"absent", "queued", "running"}
Wakes == 1..MaxWakes
Base == [attempt |-> 0, spawns |-> 0, wakes |-> [w \in Wakes |-> "none"], wakeEntries |-> {}, leaderChecks |-> [w \in Wakes |-> 0],
         wakeMode |-> [w \in Wakes |-> "none"], turnMode |-> "explicit", leaderRun |-> 1, row |-> "absent", turn |-> "idle", parent |-> "live",
         used |-> 0, budget |-> 1, claimed |-> FALSE, handoff |-> FALSE,
         renewed |-> FALSE, budgetRead |-> 0, sampledStatus |-> "absent", sampledUsed |-> 0, budgetBefore |-> 0, budgetAfter |-> 0, taskCancel |-> {}, q |-> "none", kind |-> "none",
         entries |-> {}, cancelled |-> {}, grant |-> 0, history |-> {}, bad |-> {}]
Init == s = Base

\* gateway/state.clj:9100-9159,9214-9264. Same-key/same-input retry returns the prior row.
Spawn == /\ s.spawns < 2
         /\ s.attempt = 0
         /\ s.parent = "live"
         /\ s' = [s EXCEPT !.attempt = 1, !.spawns = @ + 1, !.row = "queued", !.turn = "queued", !.grant = 1]
RetrySpawn == s.attempt > 0 /\ UNCHANGED vars

\* gateway/state.clj:7192-7223. Managed wake uses the ordinary turn slot.
TurnStarted == /\ s.turn = "queued"
               /\ s.row = "queued"
               /\ (s.turnMode = "raw" \/ s.grant = s.attempt)
               /\ s' = [s EXCEPT !.turn = "running"]

\* session/agents.clj:506-528; persistance/sqlite/core.clj:6606-6620.
ClaimIteration == /\ s.turn = "running"
                  /\ s.row \in {"queued", "running"}
                  /\ s.q \notin {"waiting", "answered"}
                  /\ s.budgetRead # s.attempt
                  /\ s.used < s.budget
                  /\ s' = [s EXCEPT !.row = "running", !.used = @ + 1,
                             !.claimed = TRUE, !.handoff = FALSE]

\* session/agents.clj:529-540. One extra handoff, unless ask-budget renews it once.
Handoff == /\ s.turn = "running" /\ s.row = "running"
           /\ s.used = s.budget /\ s.claimed /\ ~s.handoff /\ s.budgetRead # s.attempt
           /\ s.q \notin {"waiting", "answered"}
           /\ s' = [s EXCEPT !.handoff = TRUE]

\* session/agents.clj:532-548; sqlite/core.clj:6564-6581. The write checks the sampled attempt and exhaustion.
ExhaustionReady == /\ s.turn = "running" /\ s.row \in {"queued", "running"}
                   /\ s.used = s.budget /\ (~s.claimed \/ s.handoff)
                   /\ s.q \notin {"waiting", "answered"}
ObserveExhaustion == /\ SplitBudgetWrite /\ ExhaustionReady /\ s.budgetRead = 0
                     /\ s' = [s EXCEPT !.budgetRead = s.attempt, !.sampledStatus = s.row, !.sampledUsed = s.used]
CommitExhaustion == /\ s.budgetRead # 0
                    /\ LET allowed == (~FenceBudgetWrite \/ s.used >= s.budget)
                                      /\ s.row = s.sampledStatus /\ s.used = s.sampledUsed
                                      /\ (~AttemptFence \/ s.budgetRead = s.attempt)
                       IN s' = [s EXCEPT !.budgetRead = 0, !.sampledStatus = "absent", !.sampledUsed = 0,
                                         !.row = IF allowed THEN "budget_limited" ELSE @,
                                         !.bad = @ \cup (IF allowed /\ s.budgetRead # s.attempt THEN {"attempt"} ELSE {})
                                                   \cup (IF allowed /\ s.used < s.budget THEN {"not-exhausted"} ELSE {})]
SerialExhaustion == /\ ~SplitBudgetWrite /\ ExhaustionReady
                    /\ s' = [s EXCEPT !.row = "budget_limited"]

\* session/agents.clj:1741-1750. A durable entry and a live wait are different state.
Question(k) == /\ s.turn = "running" /\ s.row = "running" /\ s.budgetRead # s.attempt
               /\ s.parent = "live" /\ s.q = "none"
               /\ s' = [s EXCEPT !.q = "waiting", !.kind = k, !.entries = @ \cup {s.attempt}, !.budgetBefore = s.budget]

\* session/agents.clj:1899-1919; persistance/sqlite/core.clj:6656-6668.
\* An extension changes the durable budget even when there is no request. The reply is separate.
Extend == /\ s.attempt > 0 /\ s.parent = "live" /\ s.budget < MaxBudget
          /\ s' = [s EXCEPT !.budget = @ + 1]
ReplyCommitted == /\ s.q = "waiting" /\ s.parent = "live" /\ s.row = "running"
                  /\ s' = [s EXCEPT !.q = "answered"]

\* session/agents.clj:1756-1768,1815-1820. A cancel wins even if a reply is saved.
\* session/agents.clj:1002-1009,1756-1768. Task cancel is visible before the child row changes.
AttemptCancelled == s.row = "cancelled" \/ s.attempt \in s.taskCancel
ReadReply == /\ s.q = "answered"
             /\ s.row # "cancelled"
             /\ s' = [s EXCEPT !.q = "closed", !.budgetAfter = s.budget,
                        !.bad = IF AttemptCancelled THEN @ \cup {"reply"} ELSE @]
CloseQuestion == /\ s.q \in {"waiting", "answered"}
                 /\ (AttemptCancelled \/ (s.q = "waiting" /\ s.parent = "stopped"))
                 /\ s' = [s EXCEPT !.q = "closed", !.budgetAfter = s.budget]
QuestionTimeout == /\ s.q = "waiting"
                   /\ s' = [s EXCEPT !.q = "closed", !.budgetAfter = s.budget]
RenewHandoff == /\ s.kind = "budget" /\ s.q = "closed" /\ s.handoff /\ ~s.renewed
                /\ s.budgetAfter <= s.budgetBefore /\ s.budgetRead # s.attempt /\ s.row = "running"
                /\ s' = [s EXCEPT !.handoff = FALSE, !.renewed = TRUE,
                           !.bad = IF s.budgetAfter > s.budgetBefore THEN @ \cup {"renewal"} ELSE @]

\* gateway/state.clj:8852-8869. The DB cancel precedes the turn interrupt and unwind.
RequestTaskCancel == /\ s.turn \in {"queued", "running"}
                     /\ s.attempt \notin s.taskCancel /\ s.row # "cancelled"
                     /\ s' = [s EXCEPT !.taskCancel = @ \cup {s.attempt}]
Cancel == /\ s.turn \in {"queued", "running"}
          /\ s.row # "cancelled"
          /\ s' = [s EXCEPT !.row = "cancelled", !.cancelled = @ \cup {s.attempt},
                     !.turn = IF s.turn = "queued" THEN "idle" ELSE @]

\* gateway/state.clj:5228-5265. The backstop can archive the cancelled turn while its
\* old worker still holds a read. Cancellation closes a waiting question at this boundary.
CancelBackstop == /\ SplitBudgetWrite /\ s.turn = "running" /\ s.row = "cancelled"
                  /\ s' = [s EXCEPT !.turn = "idle",
                              !.q = IF @ \in {"waiting", "answered"} THEN "closed" ELSE @]

\* gateway/state.clj:4520-4541; session/agents.clj:630-658,752-793.
\* Durable child end, ordinary turn archive and attempt Task settlement share agent-lock.
TurnSettled(result) == /\ s.turn = "running" /\ s.budgetRead # s.attempt
                       /\ s.q \notin {"waiting", "answered"}
                       /\ (s.claimed \/ s.row \in Terminal)
                       /\ s' = [s EXCEPT !.turn = "idle",
                              !.row = IF s.row \in {"cancelled", "budget_limited"} THEN @
                                      ELSE IF s.handoff THEN "budget_limited" ELSE result]

\* session/agents.clj:752-793: classification of the provider failure belongs to the provider path.
ProviderFailed == TurnSettled("failed")

\* council/core.clj:221-244; gateway/state.clj:7158-7177,7192-7229,9359-9385.
\* Model a successful hand-off; an unavailable wake leaves its entry and the old attempt.
OfferWake(w, mode) == /\ s.turn = "idle" /\ s.row \in Terminal /\ s.wakes[w] = "none"
                /\ s' = [s EXCEPT !.wakes[w] = "pending", !.wakeEntries = @ \cup {w}, !.wakeMode[w] = mode]
\* session/agents.clj:84-93,2080-2084; gateway/state.clj:7224-7258,8083-8099,9406-9415.
\* A split raw read holds agent-lock until the wake binds a turn or refuses admission.
ReadHoldingLock(w) == s.wakes[w] = "pending" /\ s.leaderChecks[w] # 0
WakeHoldsLock == \E w \in Wakes : ReadHoldingLock(w)
ReadLeader(w) == /\ SplitLeaderRead /\ s.wakeMode[w] = "raw"
                 /\ s.wakes[w] = "pending" /\ s.row = "cancelled" /\ ~WakeHoldsLock
                 /\ s.turn = "idle" /\ s.parent = "live" /\ s.leaderChecks[w] = 0
                 /\ s' = [s EXCEPT !.leaderChecks[w] = s.leaderRun]
FollowUp(w) == /\ s.wakes[w] = "pending"
            /\ s.turn = "idle" /\ s.row \in Terminal /\ s.attempt < MaxAttempts
            /\ (~WakeHoldsLock \/ ReadHoldingLock(w))
            /\ s.used < s.budget
            /\ (s.row # "cancelled" \/ IF SplitLeaderRead /\ s.wakeMode[w] = "raw"
                  THEN s.leaderChecks[w] # 0
                       /\ (~LeaderRunFence \/ s.leaderChecks[w] = s.leaderRun)
                  ELSE s.parent = "live")
            /\ s' = [s EXCEPT !.attempt = @ + 1, !.row = "queued", !.turn = "queued",
                      !.history = @ \cup {<<s.attempt, s.row>>}, !.wakes[w] = "bound",
                      !.leaderChecks = [x \in Wakes |-> 0], !.turnMode = s.wakeMode[w],
                      !.q = "none", !.kind = "none", !.budgetBefore = 0, !.budgetAfter = 0,
                      !.claimed = FALSE, !.handoff = FALSE, !.renewed = FALSE,
                      !.bad = @ \cup (IF s.row = "cancelled" /\ s.parent = "stopped" THEN {"restart"} ELSE {})
                                \cup (IF SplitLeaderRead /\ s.wakeMode[w] = "raw" /\ s.row = "cancelled"
                                         /\ s.leaderChecks[w] # s.leaderRun THEN {"leader"} ELSE {})]
\* gateway/state.clj:8930-8936,9368-9378. The follow-up sets its own grant before submit.
BindGrant == /\ s.turnMode = "explicit" /\ s.turn = "queued" /\ s.row = "queued" /\ s.grant # s.attempt
             /\ s' = [s EXCEPT !.grant = s.attempt]
RefuseWake(w) == /\ s.wakes[w] = "pending"
                 /\ s' = [s EXCEPT !.wakes[w] = "refused"]

\* session/agents.clj:1737-1767; gateway/state.clj:9274-9282,9307-9316.
StopLeader == /\ s.parent # "stopped" /\ (~FenceLeaderRead \/ ~WakeHoldsLock)
              /\ s' = [s EXCEPT !.parent = "stopped"]
ParentSuspends == /\ s.parent = "live" /\ s' = [s EXCEPT !.parent = "human"]
ReplaceLeader == /\ s.parent = "stopped" /\ s.leaderRun < MaxLeaderRuns
                 /\ s' = [s EXCEPT !.parent = "live", !.leaderRun = @ + 1]
ParentResumes == /\ s.parent = "human" /\ s' = [s EXCEPT !.parent = "live"]

Idle == UNCHANGED vars
Next == \/ Spawn \/ RetrySpawn \/ TurnStarted \/ ClaimIteration \/ Handoff
        \/ ObserveExhaustion \/ CommitExhaustion \/ SerialExhaustion \/ Extend
        \/ \E k \in {"question", "budget"} : Question(k)
        \/ ReplyCommitted \/ ReadReply \/ CloseQuestion \/ QuestionTimeout \/ RenewHandoff
        \/ RequestTaskCancel \/ Cancel \/ CancelBackstop \/ TurnSettled("completed") \/ ProviderFailed
        \/ \E w \in Wakes : ReadLeader(w) \/ FollowUp(w) \/ RefuseWake(w)
                               \/ \E mode \in {"raw", "explicit"} : OfferWake(w, mode)
        \/ BindGrant \/ StopLeader \/ ReplaceLeader \/ ParentSuspends \/ ParentResumes \/ Idle
Spec == Init /\ [][Next]_vars

TypeOK == /\ s.attempt \in 0..MaxAttempts /\ s.row \in Phases
          /\ s.spawns \in 0..2 /\ s.wakeEntries \subseteq Wakes
          /\ s.leaderRun \in 1..MaxLeaderRuns
          /\ s.leaderChecks \in [Wakes -> 0..MaxLeaderRuns]
          /\ s.wakeMode \in [Wakes -> {"none", "raw", "explicit"}]
          /\ s.turnMode \in {"raw", "explicit"}
          /\ s.wakes \in [Wakes -> {"none", "pending", "bound", "refused"}]
          /\ s.turn \in {"idle", "queued", "running"} /\ s.parent \in {"live", "human", "stopped"}
          /\ s.used \in 0..MaxBudget /\ s.budget \in 1..MaxBudget
          /\ s.claimed \in BOOLEAN /\ s.handoff \in BOOLEAN /\ s.renewed \in BOOLEAN
          /\ s.sampledStatus \in Phases /\ s.sampledUsed \in 0..MaxBudget
          /\ s.budgetRead \in 0..MaxAttempts /\ s.taskCancel \subseteq 1..MaxAttempts
          /\ s.budgetBefore \in 0..MaxBudget /\ s.budgetAfter \in 0..MaxBudget /\ s.grant \in 0..MaxAttempts
          /\ s.q \in {"none", "waiting", "answered", "closed"}
          /\ s.kind \in {"none", "question", "budget"}
          /\ s.entries \subseteq 1..MaxAttempts /\ s.cancelled \subseteq 1..MaxAttempts
          /\ s.history \subseteq (1..MaxAttempts) \X Terminal
          /\ s.bad \subseteq {"restart", "reply", "attempt", "leader", "renewal", "not-exhausted"}
CancelledStaysCancelled == /\ s.attempt \in s.cancelled => s.row = "cancelled"
                           /\ \A a \in s.cancelled : a < s.attempt => <<a, "cancelled">> \in s.history
NoReplyAfterCancel == "reply" \notin s.bad
NoRestartAfterLeaderStops == "restart" \notin s.bad
GrantBelongsToAttempt == s.turn = "running" /\ s.turnMode = "explicit" => s.grant = s.attempt
BudgetBound == s.used <= s.budget
OneHistoryRow == \A a \in 1..(s.attempt-1) : \E r \in Terminal :
                   /\ <<a, r>> \in s.history
                   /\ \A other \in Terminal : <<a, other>> \in s.history => other = r
QuestionEntryKept == s.q # "none" => s.attempt \in s.entries
OneSpawn == s.spawns <= 1
WakeEntryKept == \A w \in Wakes : s.wakes[w] # "none" => w \in s.wakeEntries
OnlyExhaustedWrites == "not-exhausted" \notin s.bad
AttemptOwnsWrite == "attempt" \notin s.bad
LeaderRunOwnsWake == "leader" \notin s.bad
RenewOnlyWithoutIncrease == "renewal" \notin s.bad
====
