---- MODULE GatewayReplay_AtomicCut ----
EXTENDS Naturals, Integers, Sequences, FiniteSets

\* One SessionId and one turn. GatewayJournal owns restart and the foreign journal.
\* Input cursors may be ahead. A supported client applies the ready cursor and gaps.
\* The appenders share the event lock; their identities do not affect its transitions.
CONSTANTS MaxSeq, RingCap, QueueCap, Stress, AtomicCut, CheckRetained,
          SignalGap, SignalFloor, CheckCanonical, CheckMonotonic
VARIABLES head, floor, ring, kind, rejected, phase, tries, asked, base, ahead,
          plan, page, through, captureFloor, queue, need, gap, last, output,
          retiredRead
s == <<head, floor, ring, kind, rejected, phase, tries, asked, base, ahead,
       plan, page, through, captureFloor, queue, need, gap, last, output,
       retiredRead>>
SeqIds == 1..MaxSeq
Kinds == {"stream", "terminal", "snapshot", "transient", "oversized", "missing", "invalid", "unassigned"}
Elems(q) == {q[i] : i \in 1..Len(q)}
Open == phase \in {"ready", "replay", "marker", "live"}
FoundTerminal(ids) == \E i \in ids : kind[i] = "terminal"

Init == /\ head = 0 /\ floor = 0 /\ ring = <<>>
        /\ kind = [i \in SeqIds |-> "unassigned"] /\ rejected = FALSE
        /\ phase = "off" /\ tries = 0 /\ asked = 0 /\ base = 0 /\ ahead = FALSE
        /\ plan = <<>> /\ page = 0 /\ through = 0 /\ captureFloor = 0
        /\ queue = <<>> /\ need = {} /\ gap = 0 /\ last = 0 /\ output = <<>>
        /\ retiredRead = FALSE

\* state.clj:904-953,1034-1046,1283-1333; replay_ring.clj:107-189. Size cap stands for count/bytes.
\* A missing descriptor clears the ring but the live sink still sees the event.
\* The terminal ends this turn. An ephemeral frame after it is allowed.
Publish(k) ==
    /\ head < MaxSeq
    /\ k \in Kinds \ {"unassigned"}
    /\ (k # "invalid" \/ (Stress /\ ~CheckCanonical))
    /\ (k # "missing" \/ Stress)
    /\ (~FoundTerminal(1..head) \/ k = "transient")
    /\ LET n == head + 1
           kept == IF k = "snapshot" THEN SelectSeq(ring, LAMBDA i : kind[i] # k) ELSE ring
           full == k # "transient" /\ Len(kept) = RingCap
           overflow == Open /\ Len(queue) = QueueCap
       IN /\ head' = n /\ kind' = [kind EXCEPT ![n] = k]
          /\ floor' = (IF k = "missing" THEN n ELSE IF full THEN kept[1] ELSE floor)
          /\ ring' = IF k = "missing" THEN <<>> ELSE IF k = "transient" THEN ring
                      ELSE Append(IF full THEN Tail(kept) ELSE kept, n)
          /\ phase' = IF overflow THEN "off" ELSE phase
          /\ queue' = IF Open /\ ~overflow THEN Append(queue,n) ELSE queue
          /\ need' = IF phase \in {"cut", "ready", "replay", "marker", "live"} THEN need \cup {n} ELSE need
    /\ UNCHANGED <<rejected, tries, asked, base, ahead, plan, page, through, captureFloor,
                   gap, last, output, retiredRead>>

\* wire.clj:60-86; state.clj:1283-1308. A colliding map never consumes a cursor.
RejectWire ==
    /\ Stress /\ ~rejected /\ head < MaxSeq
    /\ rejected' = TRUE
    /\ UNCHANGED <<head, floor, ring, kind, phase, tries, asked, base, ahead, plan,
                   page, through, captureFloor, queue, need, gap, last, output, retiredRead>>

\* server.clj:803-850,1023-1031. Effective cursor resolves before capture. The reduced
\* running-turn rewind is 0; after the terminal use the present high-water.
Resolve(req) ==
    /\ phase = "off" /\ tries < (IF Stress THEN 2 ELSE 1)
    /\ asked' = req /\ ahead' = (req > head)
    /\ base' = IF req < 0 \/ req > head \/ req < floor
               THEN IF head > 0 /\ ~FoundTerminal(1..head) THEN 0 ELSE head
               ELSE req
    /\ tries' = tries + 1 /\ phase' = "resolve"
    /\ UNCHANGED <<head, floor, ring, kind, rejected, plan, page, through,
                   captureFloor, queue, need, gap, last, output, retiredRead>>

\* state.clj:1052-1071,1124-1129,1500-1517,1528-1531. Capture and sink registration share the lock.
Capture(mode) ==
    /\ phase = "resolve"
    /\ LET win == SelectSeq(ring, LAMBDA i : i > base)
       IN plan' = IF mode = "settled" /\ FoundTerminal(Elems(win))
                  THEN SelectSeq(win, LAMBDA i : kind[i] # "stream") ELSE win
    /\ phase' = IF FALSE THEN "ready" ELSE "cut"
    /\ through' = head /\ captureFloor' = floor /\ page' = 0 /\ queue' = <<>>
    /\ gap' = 0 /\ last' = base /\ output' = <<>> /\ need' = Elems(plan')
    /\ UNCHANGED <<head, floor, ring, kind, rejected, tries, asked, base, ahead, retiredRead>>

RegisterLate == /\ phase = "cut" /\ phase' = "ready"
                /\ UNCHANGED <<head, floor, ring, kind, rejected, tries, asked, base, ahead,
                               plan, page, through, captureFloor, queue, need, gap,
                               last, output, retiredRead>>

\* server.clj:1033-1042. Ready reset may lower the client's last cursor.
NeedsInitialGap == ahead \/ base < captureFloor \/ (asked >= 0 /\ asked < captureFloor)

Ready ==
    /\ phase = "ready" /\ phase' = "replay"
    /\ IF SignalFloor /\ NeedsInitialGap
       THEN /\ gap' = (IF base > captureFloor THEN base ELSE captureFloor) /\ last' = (IF base > captureFloor THEN base ELSE captureFloor)
       ELSE UNCHANGED <<gap,last>>
    /\ UNCHANGED <<head, floor, ring, kind, rejected, tries, asked, base, ahead,
                   plan, page, through, captureFloor, queue, need, output, retiredRead>>

\* state.clj:1098-1116,1131-1144; server.clj:1044-1055. Check and read under one lock.
\* A loaded page is independent of later removal. A page is one row in this model.
AbortReplay(corrupt) ==
    /\ plan' = <<>> /\ page' = 0 /\ retiredRead' = retiredRead
    /\ phase' = IF SignalGap THEN "marker" ELSE phase
    /\ UNCHANGED <<gap,last>>
    /\ ring' = (IF corrupt THEN <<>> ELSE ring) /\ floor' = (IF corrupt THEN head ELSE floor)

ReadPage ==
    /\ phase = "replay" /\ page = 0 /\ plan # <<>>
    /\ LET n == Head(plan) IN
       IF n \notin Elems(ring) /\ CheckRetained
       THEN AbortReplay(FALSE)
       ELSE /\ plan' = Tail(plan) /\ page' = n /\ phase' = phase
            /\ retiredRead' = (retiredRead \/ n \notin Elems(ring))
            /\ UNCHANGED <<gap,last,ring,floor>>
    /\ UNCHANGED <<head, kind, rejected, tries, asked, base, ahead,
                   through, captureFloor, queue, need, output>>

\* state.clj:1073-1082,1108-1116. A corrupt body clears the current ring.
ReadCorrupt ==
    /\ Stress /\ phase = "replay" /\ page = 0 /\ plan # <<>>
    /\ Head(plan) \in Elems(ring)
    /\ AbortReplay(TRUE)
    /\ UNCHANGED <<head, kind, rejected, tries, asked, base, ahead,
                   through, captureFloor, queue, need, output>>

\* server.clj:645-659,1011-1019. An oversized body yields an elision with the same cursor.
\* Record the cursor, not the payload bytes, for both normal frames and elisions.
Allows(n) == n > last \/ ~CheckMonotonic
Write(n) == IF Allows(n)
            THEN /\ output' = Append(output,n) /\ last' = n
            ELSE UNCHANGED <<output,last>>

\* server.clj:1011-1019,1049-1055. Coverage changes only if write! accepts the marker.
WriteGap == /\ phase = "marker" /\ phase' = "replay"
            /\ IF Allows(through) THEN /\ gap' = through /\ last' = through
                                  ELSE UNCHANGED <<gap,last>>
            /\ UNCHANGED <<head, floor, ring, kind, rejected, tries, asked, base, ahead,
                           plan, page, through, captureFloor, queue, need, output, retiredRead>>

WritePage == /\ phase = "replay" /\ page # 0 /\ Write(page) /\ page' = 0
             /\ UNCHANGED <<head, floor, ring, kind, rejected, phase, tries, asked, base, ahead,
                            plan, through, captureFloor, queue, need, gap, retiredRead>>

\* server.clj:963-973,1044-1073. One writer; finish replay before draining the queue.
Live == /\ phase = "replay" /\ page = 0 /\ plan = <<>> /\ phase' = "live"
        /\ UNCHANGED <<head, floor, ring, kind, rejected, tries, asked, base, ahead, plan,
                       page, through, captureFloor, queue, need, gap, last, output, retiredRead>>

Drain == /\ phase = "live" /\ queue # <<>> /\ Write(Head(queue)) /\ queue' = Tail(queue)
         /\ UNCHANGED <<head, floor, ring, kind, rejected, phase, tries, asked, base, ahead,
                        plan, page, through, captureFloor, need, gap, retiredRead>>

\* Stress the write guard with a repeated delivery of the last written frame.
\* This is a writer seam test, not a claim that atomic capture enqueues it twice.
RetryWrite == /\ Stress /\ phase = "live" /\ output # <<>> /\ last = output[Len(output)]
              /\ Len(output) <= MaxSeq /\ Write(last)
              /\ UNCHANGED <<head, floor, ring, kind, rejected, phase, tries, asked, base, ahead,
                             plan, page, through, captureFloor, queue, need, gap, retiredRead>>

Disconnect == /\ Open /\ phase' = "off"
              /\ UNCHANGED <<head, floor, ring, kind, rejected, tries, asked, base, ahead, plan,
                             page, through, captureFloor, queue, need, gap, last, output,
                             retiredRead>>

Done == /\ phase = "off" \/ (phase = "live" /\ queue = <<>>)
        /\ UNCHANGED s

Next == \/ \E k \in Kinds : Publish(k)
        \/ RejectWire
        \/ \E req \in (IF tries = 0 THEN (IF Stress THEN {-1, 0, MaxSeq + 1} ELSE {0}) ELSE {last}) : Resolve(req)
        \/ \E mode \in {"full", "settled"} : Capture(mode)
        \/ RegisterLate \/ Ready \/ ReadPage \/ ReadCorrupt \/ WriteGap \/ WritePage \/ Live \/ Drain \/ RetryWrite \/ Disconnect \/ Done

\* Focused current-code check: the write failure lands after cursor resolution.
MissingRace == \/ (phase = "off" /\ head = 0 /\ Publish("stream"))
               \/ (head = 1 /\ Resolve(0))
               \/ (phase = "resolve" /\ head = 1 /\ Publish("missing"))
               \/ (head = 2 /\ Capture("full"))
               \/ Ready \/ Live \/ Done

TypeOK == /\ head \in 0..MaxSeq /\ floor \in 0..head
          /\ ring \in Seq(SeqIds) /\ Len(ring) <= RingCap
          /\ kind \in [SeqIds -> Kinds] /\ queue \in Seq(SeqIds) /\ Len(queue) <= QueueCap
          /\ need \subseteq 1..head /\ plan \in Seq(SeqIds) /\ page \in 0..head
          /\ through \in 0..head /\ captureFloor \in 0..through /\ gap \in 0..head
          /\ last \in 0..head /\ output \in Seq(SeqIds) /\ base \in 0..head
          /\ phase \in {"off", "resolve", "cut", "ready", "replay", "marker", "live"}
          /\ tries \in 0..2 /\ asked \in -1..(MaxSeq + 1)
          /\ ahead \in BOOLEAN /\ rejected \in BOOLEAN /\ retiredRead \in BOOLEAN

NoRetiredRead == ~retiredRead
CanonicalBeforePublication == \A i \in 1..head : kind[i] # "invalid"
StrictWrites == \A i \in 1..(Len(output)-1) : output[i] < output[i+1]
CapturedFloorReported == (phase = "live" /\ captureFloor > 0 /\ NeedsInitialGap) => gap >= captureFloor
NoSilentHole == phase = "live" => need \subseteq Elems(output) \cup Elems(queue) \cup (1..gap)

Read == ReadPage \/ ReadCorrupt
FairSpec == /\ Init /\ [][Next]_s
            /\ WF_s(Ready) /\ WF_s(Read) /\ WF_s(WritePage) /\ WF_s(WriteGap) /\ WF_s(Live) /\ WF_s(Drain)
StableDrain == (Open /\ head = MaxSeq) ~> (~Open \/ (phase = "live" /\ queue = <<>>))
====
