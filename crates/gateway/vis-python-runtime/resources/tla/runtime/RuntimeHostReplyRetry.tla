---- MODULE RuntimeHostReplyRetry ----
EXTENDS Naturals

\* Assumption: One native thread, one SessionId, one tool, and the same JSON
\* body for both callbacks. CallbackId is a model identity, not a C argument.
CONSTANT SharedInvocation
InvocationId(c) == IF SharedInvocation THEN 1 ELSE c
VARIABLES callback, phase, cache, source, longReply, interrupted, count
vars == <<callback, phase, cache, source, longReply, interrupted, count>>

Init ==
    /\ callback = 0
    /\ phase = "done"
    /\ cache = 0
    /\ source = 0
    /\ longReply = FALSE
    /\ interrupted = FALSE
    /\ count = 0

Begin ==
    /\ phase = "done"
    /\ callback < 2
    /\ callback' = callback + 1
    /\ phase' = "first"
    /\ source' = 0
    /\ longReply' = FALSE
    /\ interrupted' = FALSE
    /\ count' = 0
    /\ UNCHANGED cache

UpcallWith(useCache) ==
    /\ phase \in {"first", "retry"}
    /\ LET hit == useCache /\ cache # 0 /\ InvocationId(cache) = InvocationId(callback)
       IN /\ source' = IF hit THEN cache ELSE callback
          /\ count' = IF hit THEN count ELSE count + 1
          /\ IF phase = "retry" THEN longReply' = FALSE
                               ELSE IF hit THEN longReply' = TRUE
                                           ELSE longReply' \in BOOLEAN
          /\ cache' = IF longReply' THEN source' ELSE 0
    /\ phase' = IF phase = "first" THEN "firstReturned" ELSE "retryReturned"
    /\ UNCHANGED <<callback, interrupted>>

Upcall == UpcallWith(TRUE)

Interrupt ==
    /\ phase \in {"firstReturned", "retryReturned"}
    /\ ~interrupted
    /\ interrupted' = TRUE
    /\ UNCHANGED <<callback, phase, cache, source, longReply, count>>

AbortWith(discard) ==
    /\ phase \in {"firstReturned", "retryReturned"}
    /\ interrupted \/ (phase = "firstReturned" /\ longReply)
    /\ phase' = "done"
    /\ cache' = IF discard THEN 0 ELSE cache
    /\ UNCHANGED <<callback, source, longReply, interrupted, count>>

Abort == AbortWith(TRUE)

Resume(nextPhase) ==
    /\ phase' = nextPhase
    /\ UNCHANGED <<callback, cache, source, longReply, interrupted, count>>

ContinueFirstWith(allowed) ==
    /\ phase = "firstReturned"
    /\ allowed
    /\ Resume(IF longReply THEN "retry" ELSE "delivered")

ContinueFirst == ContinueFirstWith(~interrupted)

ContinueRetryWith(allowed) ==
    /\ phase = "retryReturned"
    /\ allowed
    /\ Resume("delivered")

ContinueRetry == ContinueRetryWith(~interrupted)

Finish ==
    /\ phase = "delivered"
    /\ phase' = "done"
    /\ UNCHANGED <<callback, cache, source, longReply, interrupted, count>>

Next == Begin \/ Upcall \/ Interrupt \/ Abort \/ ContinueFirst \/ ContinueRetry \/ Finish

NoStaleReply == phase # "delivered" \/ source = callback
InvokeOnce == count <= 1
InterruptBeforeDelivery == phase # "delivered" \/ ~interrupted
====
