---- MODULE SessionBlock_overwrittenCancel ----
EXTENDS SessionBlock

OverwriteQueuedCancel ==
    /\ Open /\ s.phase = "queued" /\ s.block \in s.pendingCancels
    /\ s' = [s EXCEPT !.pendingCancels = {3}]

FaultNext == Next \/ OverwriteQueuedCancel
====
