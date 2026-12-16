---- MODULE SessionBlock ----
EXTENDS Naturals

CONSTANT ExtraCancel
VARIABLE s

EvalLive == s.phase # "idle"
Running == s.phase \in {"run", "wait"}
Open == s.link = "open"

Init ==
    s = [block |-> 0, phase |-> "idle", link |-> "open",
         pendingCancels |-> {}, queuedCancel |-> FALSE, cancelled |-> FALSE,
         badStart |-> FALSE, badTarget |-> FALSE, result |-> "none",
         future |-> "none", replyId |-> 0, caller |-> 0,
         shellWaitValid |-> TRUE, laneOp |-> "none", earlyLaneOp |-> FALSE,
         missedTimeout |-> FALSE]

QueueEval ==
    /\ Open /\ ~EvalLive /\ s.block < 2 /\ s.laneOp \in {"none", "captured"}
    /\ s' = [s EXCEPT !.block = @ + 1, !.phase = "queued",
                      !.queuedCancel = FALSE, !.cancelled = FALSE, !.result = "none",
                      !.future = "none", !.replyId = 0, !.caller = 0, !.shellWaitValid = TRUE]

BeginWith(honorCancel) ==
    /\ Open /\ s.phase = "queued"
    /\ LET skip == honorCancel /\ s.block \in s.pendingCancels
       IN s' = [s EXCEPT !.phase = IF skip THEN "return" ELSE "run",
                         !.pendingCancels = @ \ {s.block}, !.badStart = @ \/ (~skip /\ s.queuedCancel),
                         !.result = IF skip THEN "cancelled" ELSE "none"]

Begin == BeginWith(TRUE)

CancelWith(id, matchTarget) ==
    /\ Open
    /\ IF Running /\ matchTarget
       THEN s' = [s EXCEPT !.cancelled = TRUE, !.badTarget = @ \/ id # s.block]
       ELSE IF s.phase = "queued" /\ id = s.block
            THEN s' = [s EXCEPT !.pendingCancels = @ \cup {id}, !.queuedCancel = TRUE]
            ELSE UNCHANGED s

Cancel ==
    /\ EvalLive
    /\ \E id \in {s.block, 3}:
        /\ id = s.block \/ s.phase # "queued" \/ ExtraCancel
        /\ CancelWith(id, id = s.block)

RequestWith(caller, waitValid, matchBlock, checkWait) ==
    /\ Open /\ s.phase = "run" /\ s.future = "none"
    /\ matchBlock /\ checkWait
    /\ s' = [s EXCEPT !.phase = "wait", !.future = "waiting",
                      !.caller = caller, !.shellWaitValid = waitValid]

Request ==
    \E caller \in {0, s.block}, waitValid \in BOOLEAN:
        RequestWith(caller, waitValid, caller = s.block, waitValid)

ReceiveWith(id, kind, matchId) ==
    /\ Open /\ s.phase = "wait" /\ s.future = "waiting"
    /\ matchId
    /\ s' = [s EXCEPT !.future = kind, !.replyId = id]

Receive ==
    \E id \in 1..2, kind \in {"value", "error"}: ReceiveWith(id, kind, id = s.block)

Resume ==
    /\ Open /\ s.phase = "wait" /\ s.future \in {"value", "error"}
    /\ s' = [s EXCEPT !.phase = "run"]

PrepareResult(guestResult, honorCancel, missedTimeout) ==
    /\ Open /\ s.phase = "run"
    /\ s' = [s EXCEPT !.phase = "return", !.missedTimeout = @ \/ missedTimeout,
                      !.result = IF honorCancel /\ s.cancelled THEN "cancelled" ELSE guestResult]

FinishWith(guestResult, honorCancel) == PrepareResult(guestResult, honorCancel, FALSE)
Finish == \E guestResult \in {"ok", "guest_error"}: FinishWith(guestResult, TRUE)

\* For a local scope with no prior cancellation and no exception from its body.
ScopeExitWith(due, checkClock) ==
    LET expired == checkClock /\ due
    IN PrepareResult(IF expired THEN "guest_error" ELSE "ok", TRUE, due /\ ~expired)

ScopeExit == \E due \in BOOLEAN: ScopeExitWith(due, TRUE)

SendEvalReply ==
    /\ Open /\ s.phase = "return"
    /\ s' = [s EXCEPT !.phase = "idle"]

QueueLaneOp ==
    /\ Open /\ s.block # 0 /\ s.laneOp \in {"none", "captured"}
    /\ \E op \in {"capture", "stop"}:
        /\ op = "stop" \/ s.laneOp = "none"
        /\ s' = [s EXCEPT !.laneOp = op]

RunLaneOpWith(laneFree) ==
    /\ Open /\ s.laneOp \in {"capture", "stop"} /\ laneFree
    /\ s' = [s EXCEPT !.laneOp = IF @ = "capture" THEN "captured" ELSE "stopped",
                      !.link = IF s.laneOp = "stop" THEN "stop" ELSE @,
                      !.earlyLaneOp = @ \/ EvalLive]

RunLaneOp == RunLaneOpWith(~EvalLive)

ReadEnd ==
    /\ Open
    /\ \E reason \in {"eof", "deadline"}:
        /\ reason = "eof" \/ EvalLive
        /\ s' = [s EXCEPT !.link = reason]

PumpExit ==
    /\ s.link \in {"eof", "deadline", "stop"}
    /\ s' = [s EXCEPT !.link = "closed", !.phase = "idle",
                      !.future = IF @ = "waiting" THEN "gone" ELSE @]

Next == QueueEval \/ Begin \/ Cancel \/ Request \/ Receive \/ Resume \/ Finish \/ ScopeExit
        \/ SendEvalReply \/ QueueLaneOp \/ RunLaneOp \/ ReadEnd \/ PumpExit

QueuedCancelPreventsStart == ~s.badStart
CancelTargetsActiveBlock == ~s.badTarget
RequestsUseActiveBlock == s.future = "none" \/ s.caller = s.block
ShellWaitNeedsValidTimeout == s.future = "none" \/ s.shellWaitValid
ReplyMatchesRequest == s.replyId = 0 \/ s.replyId = s.block
CancelWinsEvalResult == s.phase # "return" \/ ~s.cancelled \/ s.result = "cancelled"
LaneOpsFollowEvalReply == ~s.earlyLaneOp
ExpiredScopeRaisesTimeout == ~s.missedTimeout
CloseFailsPending == s.link # "closed" \/ s.future # "waiting"
====
