---- MODULE GatewayFleetFanOut_WriteNewest ----
EXTENDS Naturals, Sequences, FiniteSets
CONSTANTS MaxEvent, QueueCap, BlockingClose, InlineClose
Subscribers == {1, 2}
EventIds == 1..MaxEvent

VARIABLES life, ready, queues, sent, seq, pending, badReady, badOverflow, lostPeers
vars == <<life, ready, queues, sent, seq, pending, badReady, badOverflow, lostPeers>>

Init ==
    /\ life = [c \in Subscribers |-> "new"]
    /\ ready = {}
    /\ queues = [c \in Subscribers |-> <<>>]
    /\ sent = [c \in Subscribers |-> <<>>]
    /\ seq = 0
    /\ pending = {}
    /\ badReady = FALSE
    /\ badOverflow = FALSE
    /\ lostPeers = FALSE

Attach(c) ==
    /\ life[c] = "new"
    /\ life' = [life EXCEPT ![c] = "attached"]
    /\ UNCHANGED <<ready, queues, sent, seq, pending, badReady, badOverflow, lostPeers>>

Ready(c) ==
    /\ c \notin ready
    /\ life[c] \in {"new", "attached"}
    /\ life[c] = "attached"
    /\ ready' = ready \cup {c}
    /\ badReady' = (badReady \/ life[c] # "attached")
    /\ UNCHANGED <<life, queues, sent, seq, pending, badOverflow, lostPeers>>

CloseInProgress == \E c \in Subscribers : life[c] = "closing"

Publish ==
    /\ pending = {}
    /\ AppenderDoesNotWaitForSocket
    /\ seq < MaxEvent
    /\ seq' = seq + 1
    /\ pending' = {c \in Subscribers : life[c] = "attached"}
    /\ UNCHANGED <<life, ready, queues, sent, badReady, badOverflow, lostPeers>>

Offer(c) ==
    /\ c \in pending
    /\ AppenderDoesNotWaitForSocket
    /\ pending' = pending \ {c}
    /\ IF Len(queues[c]) < QueueCap
          THEN /\ queues' = [queues EXCEPT ![c] = Append(@, seq)]
               /\ UNCHANGED <<life, badOverflow>>
          ELSE /\ life' = [life EXCEPT ![c] = IF BlockingClose THEN "closing" ELSE "closed"]
               /\ badOverflow' = (badOverflow \/ life'[c] = "attached")
               /\ UNCHANGED queues
    /\ UNCHANGED <<ready, sent, seq, badReady, lostPeers>>

\* A sink exception must not stop iteration over the captured subscriber set.
SinkThrows(c) ==
    /\ c \in pending
    /\ AppenderDoesNotWaitForSocket
    /\ life' = [life EXCEPT ![c] = "closed"]
    /\ pending' = pending \ {c}
    /\ lostPeers' = (lostPeers \/ ~((pending \ {c}) \subseteq pending'))
    /\ UNCHANGED <<ready, queues, sent, seq, badReady, badOverflow>>

Write(c) ==
    /\ c \in ready
    /\ life[c] = "attached"
    /\ Len(queues[c]) > 0
    /\ queues' = [queues EXCEPT ![c] = SubSeq(@,1,Len(@)-1)]
    /\ sent' = [sent EXCEPT ![c] = Append(@, queues[c][Len(queues[c])])]
    /\ UNCHANGED <<life, ready, seq, pending, badReady, badOverflow, lostPeers>>

CloseReturns(c) ==
    /\ life[c] = "closing"
    /\ life' = [life EXCEPT ![c] = "closed"]
    /\ UNCHANGED <<ready, queues, sent, seq, pending, badReady, badOverflow, lostPeers>>

Next ==
    \/ \E c \in Subscribers : Attach(c) \/ Ready(c) \/ Offer(c) \/ SinkThrows(c) \/ Write(c) \/ CloseReturns(c)
    \/ Publish
    \/ UNCHANGED vars

TypeOK ==
    /\ life \in [Subscribers -> {"new", "attached", "closing", "closed"}]
    /\ ready \subseteq Subscribers
    /\ queues \in [Subscribers -> UNION {[1..n -> EventIds] : n \in 0..QueueCap}]
    /\ sent \in [Subscribers -> UNION {[1..n -> EventIds] : n \in 0..MaxEvent}]
    /\ seq \in 0..MaxEvent
    /\ pending \subseteq Subscribers
    /\ badReady \in BOOLEAN /\ badOverflow \in BOOLEAN /\ lostPeers \in BOOLEAN

ReadyHasSubscription == ~badReady
OverflowCloses == ~badOverflow
FaultKeepsPeers == ~lostPeers
FifoWrites == \A c \in Subscribers : \A i \in 2..Len(sent[c]) : sent[c][i-1] < sent[c][i]
AppenderDoesNotWaitForSocket == ~(InlineClose /\ CloseInProgress)
====
