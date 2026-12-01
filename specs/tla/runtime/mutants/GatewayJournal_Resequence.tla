---- MODULE GatewayJournal_Resequence ----
EXTENDS Naturals, Sequences, FiniteSets

\* One SessionId. Row ids name producer records, not client seqs. 0 is an invalid line.
\* Two processes: writer A and watcher B. A can die; B can append an orphan terminal.
\* Model process death, not machine power loss. An append/close receipt is not fsync.
\* GatewayReplay owns the replay page and SSE queue. SessionTurnRuntime owns settlement.
CONSTANTS Profiles, CheckWhole, Resequence, TrackHead, ClaimReap, WaitClose,
          UseGeneration, FenceRead, DedupRows, ReserveFirst, TrimSuffix, SharedClaim
VARIABLES mode, s
vars == <<mode, s>>
Rows == 1..6
WireSeqs == 0..8
Elems(q) == {q[i] : i \in 1..Len(q)}
Max(a,b) == IF a > b THEN a ELSE b
AssignedSeq(previous,id) == IF FALSE THEN previous + 1 ELSE RowSeq(id)
Start(row) == row \in {1,3}
Script(m) == CASE m = "normal" -> <<1,2,3,4>>
               [] m = "equal" -> <<1,3>>
               [] m = "size" -> <<1,2,6,4>>
               [] m = "regrow" -> <<1,3,4>>
               [] m \in {"cursor", "orphan"} -> <<1,2>>
               [] m = "torn" -> <<1,4>>
               [] OTHER -> <<1>>
RowSeq(row) == CASE row = 1 -> 1 [] row = 2 -> 2 [] row \in {3,6} -> 3 [] row = 4 -> 4 [] OTHER -> 0
Fingerprint(file) == IF Len(file) = 0 THEN 0 ELSE Head(file)
MaxSeqOnDisk == CHOOSE n \in WireSeqs :
  /\ n \in {s.floor} \cup {RowSeq(id) : id \in Elems(s.file)}
  /\ \A id \in Elems(s.file) : n >= RowSeq(id)
  /\ n >= s.floor

Init == /\ mode \in Profiles
        /\ s = [alive |-> TRUE, step |-> 0, pending |-> 0, phase |-> "idle",
                 file |-> <<>>, suffix |-> 0, suffixJson |-> FALSE, durable |-> {}, floor |-> 0, floorQ |-> FALSE,
                 acked |-> {}, receiptTimeout |-> FALSE, oldCursor |-> 0,
                 seed |-> 0, restarted |-> FALSE, local |-> 4, off |-> 0, head |-> 0,
                 mirrored |-> {}, wrote |-> <<4>>, orphanClaims |-> 0,
                 retried |-> FALSE, recovered |-> FALSE, silent |-> FALSE,
                 incomplete |-> FALSE, skippedHead |-> FALSE, staleHead |-> FALSE,
                 closedRows |-> {}, sizeMiss |-> FALSE, duplicate |-> FALSE]

\* state.clj:1282-1326; journal.clj:1083-1122. Local publish precedes queue and receipt.
\* The slot combines the queue head and in-flight record; no producer overwrites it.
Offer ==
    /\ s.alive /\ s.step < Len(Script(mode)) /\ s.phase = "idle"
    /\ LET id == Script(mode)[s.step+1] IN
       /\ ~(mode = "equal" /\ id = 3 /\ s.off = 0)
       /\ s' = IF mode \in {"cursor", "orphan"} /\ id = 2
               THEN [s EXCEPT !.step = @+1, !.oldCursor = 2, !.floorQ = TRUE]
               ELSE [s EXCEPT !.step = @+1, !.oldCursor = RowSeq(id),
                              !.pending = id, !.phase = "queued", !.receiptTimeout = FALSE]
    /\ UNCHANGED mode

\* journal.clj:1088-1096. A transient offer can fail when the slot is busy.
DropTransient ==
    /\ mode = "normal" /\ s.alive /\ s.step = 1 /\ s.phase # "idle"
    /\ s' = [s EXCEPT !.step = 2, !.oldCursor = 2]
    /\ UNCHANGED mode

\* journal.clj:900-918,1124-1144. The async floor item is independent of local delivery.
WriteFloor == /\ s.alive /\ s.floorQ
              /\ s' = [s EXCEPT !.floor = 8, !.floorQ = FALSE]
              /\ UNCHANGED mode

\* journal.clj:974-985. A new turn truncates in place before it writes the first line.
BeginWrite ==
    /\ s.phase = "queued"
    /\ s' = IF Start(s.pending) THEN [s EXCEPT !.file = <<>>, !.suffix = 0, !.suffixJson = FALSE, !.phase = "ready"]
            ELSE IF mode = "size" /\ Len(s.file) > 2
                 THEN [s EXCEPT !.file = <<>>, !.phase = "restore"]
                 ELSE [s EXCEPT !.phase = "ready"]
    /\ UNCHANGED mode

RestoreHead == /\ s.phase = "restore"
               /\ s' = [s EXCEPT !.file = <<1>>, !.phase = "ready"]
               /\ UNCHANGED mode

\* journal.clj:986-990. A process can die before the JSON ends, or before just the LF.
WritePrefix(finishedJson) ==
    /\ mode = "torn" /\ s.alive /\ s.pending = 4 /\ s.phase = "ready" /\ s.suffix = 0
    /\ s' = [s EXCEPT !.suffix = s.pending, !.suffixJson = finishedJson, !.phase = "prefix"]
    /\ UNCHANGED mode

\* journal.clj:986-996. No check for a leftover partial line before append.
\* The parser accepts the first JSON object if it is complete, even with no LF.
\* An incomplete object can make the merged line invalid when a new row appends.
WriteLine ==
    /\ s.phase \in {"ready", "prefix"}
    /\ LET parsed == IF s.suffix \in {0,s.pending} THEN s.pending
                     ELSE IF s.suffixJson THEN s.suffix ELSE 0 IN
       s' = [s EXCEPT !.file = Append(@, parsed),
                      !.durable = (IF parsed # 0 THEN @ \cup {parsed} ELSE @),
                      !.suffix = 0, !.suffixJson = FALSE, !.phase = "written"]
    /\ UNCHANGED mode

\* journal.clj:952-954,964-1020,1029-1034,1098-1103. Close and receipt are separate.
Close == /\ s.phase = "written" /\ s' = [s EXCEPT !.phase = "closed", !.closedRows = @ \cup {s.pending}] /\ UNCHANGED mode
Receipt ==
    /\ s.phase = "closed" \/ (~WaitClose /\ s.phase = "ready")
    /\ s' = [s EXCEPT !.acked = (IF s.pending = 2 \/ s.receiptTimeout THEN @ ELSE @ \cup {s.pending}),
                      !.pending = 0, !.phase = "idle"]
    /\ UNCHANGED mode

OrphanOfferFailed == /\ s.pending = 5 /\ s.phase = "queued" /\ ~s.receiptTimeout
                     /\ s' = [s EXCEPT !.receiptTimeout = TRUE, !.pending = 0, !.phase = "idle"]
                     /\ UNCHANGED mode

Timeout ==
    /\ (s.alive \/ s.pending = 5) /\ s.phase \in {"queued", "ready", "prefix", "written"}
    /\ s.pending # 2 /\ ~s.receiptTimeout
    /\ s' = [s EXCEPT !.receiptTimeout = TRUE]
    /\ UNCHANGED mode

\* journal.clj:1277-1343. Equal length short-circuit precedes the head check.
\* A clean row takes one unit of offset. A partial row takes a unit without LF.
\* A tail pass abstracts a read with no concurrent writer between len and buffer read.
Drain ==
    /\ LET len == Len(s.file) + (IF s.suffix = 0 THEN 0 ELSE 1)
           fingerprint == Fingerprint(s.file)
        IN /\ len > 0
           /\ IF len = s.off
              THEN s' = [s EXCEPT !.staleHead = (@ \/ (s.head # 0 /\ fingerprint # s.head /\ Len(s.file) = len)),
                                !.sizeMiss = (@ \/ (mode = "size" /\ 4 \in Elems(s.file) /\ 4 \notin s.mirrored))]
              ELSE LET changed == s.head # 0 /\ fingerprint # s.head
                       off == IF (changed /\ TrackHead) \/ s.off > len THEN 0 ELSE s.off
                       end == (IF CheckWhole THEN Len(s.file) ELSE len)
                       complete == SelectSeq(SubSeq(s.file,off+1,Len(s.file)), LAMBDA r : r \notin {0,5})
                       partial == (~CheckWhole /\ s.suffix # 0 /\ s.suffixJson /\ off < len)
                       ordered == IF partial THEN Append(complete,s.suffix) ELSE complete
                       n == Len(ordered)
                       nexts == [i \in 1..n |-> AssignedSeq(s.local+i-1,ordered[i])]
                   IN s' = [s EXCEPT !.head = fingerprint, !.off = Max(off,end),
                                     !.mirrored = @ \cup Elems(ordered),
                                     !.duplicate = (@ \/ (mode = "size" /\ \E id \in Elems(complete) \cap s.mirrored : Start(id))),
                                     !.local = (IF n > 0 THEN nexts[n] ELSE @),
                                     !.wrote = @ \o nexts, !.incomplete = (@ \/ partial),
                                     !.skippedHead = (@ \/ (changed /\ off > 0))]
    /\ UNCHANGED mode

\* Process death discards the queue and pending floor, not completed kernel file writes.
Crash ==
    /\ s.alive /\ mode \in {"cursor", "orphan", "torn"} /\ s.step = 2
    /\ IF mode = "torn" THEN s.phase = "prefix" ELSE s.phase = "idle"
    /\ s' = [s EXCEPT !.alive = FALSE, !.pending = 0, !.phase = "idle", !.floorQ = FALSE]
    /\ UNCHANGED mode

\* journal.clj:1345-1389; state.clj:1173-1182. A new registry seeds from complete lines.
Restart ==
    /\ ~s.alive /\ ~s.restarted
    /\ s' = [s EXCEPT !.restarted = TRUE, !.seed = MaxSeqOnDisk, !.local = MaxSeqOnDisk,
                      !.wrote = <<MaxSeqOnDisk>>, !.off = 0, !.head = 0]
    /\ UNCHANGED mode

\* journal.clj:1147-1164,1428-1485. One local CAS before queueing an orphan terminal.
\* Model one retry. A synthetic row has no raw seq; the local delivery allocates it.
HydrateOrphan ==
    /\ s.restarted /\ Elems(s.file) \cap {1,3} # {} /\ Elems(s.file) \cap {4,5} = {}
    /\ ~s.retried /\ (s.orphanClaims = 0 \/ (~ClaimReap /\ s.receiptTimeout /\ s.phase = "idle"))
    /\ s' = [s EXCEPT !.orphanClaims = @+1, !.retried = (s.orphanClaims # 0),
                      !.pending = 5, !.phase = "queued", !.receiptTimeout = FALSE]
    /\ UNCHANGED mode

\* journal.clj:1479-1483; state.clj:1356-1364. Offer/receipt result does not gate live delivery.
RecoverLocal ==
    /\ s.orphanClaims > 0 /\ ~s.recovered /\ (s.phase = "idle" \/ s.receiptTimeout)
    /\ s' = [s EXCEPT !.recovered = TRUE, !.local = AssignedSeq(@,5),
                      !.wrote = Append(@, AssignedSeq(s.local,5))]
    /\ UNCHANGED mode

\* server.clj:836-849,1033-1054. Equality is neither ahead nor below floor.
Reconnect ==
    /\ mode = "cursor" /\ s.recovered /\ 5 \in s.acked /\ ~s.silent
    /\ s.oldCursor = s.local /\ s.oldCursor >= s.seed
    /\ s' = [s EXCEPT !.silent = TRUE]
    /\ UNCHANGED mode

Done == UNCHANGED vars
Next == Offer \/ DropTransient \/ WriteFloor \/ BeginWrite \/ RestoreHead \/ (\E finishedJson \in BOOLEAN : WritePrefix(finishedJson)) \/ WriteLine \/ Close
     \/ Receipt \/ OrphanOfferFailed \/ Timeout \/ Drain \/ Crash \/ Restart \/ HydrateOrphan \/ RecoverLocal \/ Reconnect \/ Done

TypeOK == /\ mode \in Profiles /\ s.step \in 0..Len(Script(mode))
          /\ s.file \in Seq(0..6) /\ s.suffix \in 0..5 /\ s.pending \in 0..6
          /\ s.phase \in {"idle", "queued", "ready", "restore", "prefix", "written", "closed"}
          /\ s.durable \subseteq Rows /\ s.acked \subseteq Rows /\ s.oldCursor \in WireSeqs
          /\ s.seed \in WireSeqs /\ s.floor \in WireSeqs /\ s.off \in 0..5
          /\ s.head \in 0..6 /\ s.mirrored \subseteq Rows /\ s.wrote \in Seq(Nat)
          /\ s.orphanClaims \in 0..2 /\ s.local \in Nat
NoPartialDelivery == ~s.incomplete
LocalOrder == \A i \in 1..(Len(s.wrote)-1) : s.wrote[i] < s.wrote[i+1]
NoSkipChangedHead == ~s.skippedHead
OneLocalReap == s.orphanClaims <= 1
ReceiptAfterClose == s.acked \subseteq s.closedRows
DetectEqualLengthRewrite == ~s.staleHead
RecoveredTerminalIsParseable == (mode = "torn" /\ 5 \in s.acked) => Elems(s.file) \cap {4,5} # {}
NoSilentCursorReuse == ~s.silent
NoSizeRotationHole == ~s.sizeMiss
NoDuplicateStart == ~s.duplicate

Write == (\E finishedJson \in BOOLEAN : WritePrefix(finishedJson)) \/ WriteLine
FairSpec == /\ Init /\ [][Next]_vars
            /\ WF_vars(BeginWrite) /\ WF_vars(RestoreHead) /\ WF_vars(Write)
            /\ WF_vars(Close) /\ WF_vars(Receipt)
WriteSettles == (s.phase = "queued") ~> (s.phase = "idle")

\* PROPOSAL only. These profiles do not run the current-code transitions.
\* A writer commits a new generation for each replacement. A tail read can span
\* that commit, so the snapshot and the acceptance check are separate actions.
\* A row identifier survives rotation. A terminal is keyed by turn, not local seq.
PProfiles == {"equal-head", "new-head", "short", "aba", "restart", "torn", "reapers"}
PInit == /\ mode \in Profiles \cap PProfiles
         /\ s = [gen |-> 0, file |-> (IF mode = "short" THEN <<1,2,6>> ELSE <<1,2>>),
                  off |-> (IF mode = "short" THEN 3 ELSE 2), tailGen |-> 0,
                  read |-> FALSE, readGen |-> 0, readFile |-> <<>>, seen |-> {1,2,6},
                  readN |-> 0, stale |-> FALSE, duplicate |-> FALSE, missed |-> FALSE,
                  floor |-> 1, reserve |-> FALSE, oldCursor |-> 1, alive |-> TRUE,
                  restarted |-> FALSE, nextSeq |-> 1, recovered |-> FALSE,
                  connected |-> FALSE, delivered |-> FALSE,
                  suffix |-> (mode = "torn"), ack |-> FALSE, terminal |-> FALSE,
                  deadRead |-> {}, done |-> {}]

PReplace ==
    /\ mode \in {"equal-head", "new-head", "short", "aba"}
    /\ s.gen < (IF mode = "aba" THEN 2 ELSE 1)
    /\ s' = [s EXCEPT !.gen = @+1,
                      !.file = (CASE mode = "new-head" -> <<3,4>>
                                  [] mode = "aba" /\ s.gen = 0 -> <<3,4>>
                                  [] mode = "aba" -> <<1,2>>
                                  [] OTHER -> <<1,4>>)]
    /\ UNCHANGED mode

PSample ==
    /\ mode \in {"equal-head", "new-head", "short", "aba"} /\ ~s.read /\ s.readN < 2
    /\ (mode # "aba" \/ s.gen \in {0,2})
    /\ LET changed == IF UseGeneration THEN s.tailGen # s.gen ELSE FALSE
           fresh == Len(s.file) # s.off \/ changed
           off == IF changed \/ Len(s.file) < s.off THEN 0 ELSE s.off
       IN s' = [s EXCEPT !.read = TRUE, !.readN = @+1, !.readGen = s.gen,
                         !.readFile = (IF fresh THEN SubSeq(s.file,off+1,Len(s.file)) ELSE <<>>)]
    /\ UNCHANGED mode

PAccept ==
    /\ s.read
    /\ (mode # "aba" \/ s.gen = 2)
    /\ IF ~FenceRead \/ s.readGen = s.gen
       THEN LET rows == IF DedupRows THEN Elems(s.readFile) \ s.seen ELSE Elems(s.readFile)
            IN s' = [s EXCEPT !.read = FALSE, !.tailGen = s.readGen, !.off = Len(s.file),
                              !.seen = @ \cup rows, !.stale = (@ \/ s.readGen # s.gen),
                              !.duplicate = (@ \/ rows \cap s.seen # {}),
                              !.missed = (@ \/ (4 \in Elems(s.file) /\ 4 \notin (s.seen \cup rows)))]
       ELSE s' = [s EXCEPT !.read = FALSE]
    /\ UNCHANGED mode

\* Commit the producer's range before any value in it reaches a client.
PReserve == /\ mode = "restart" /\ s.alive /\ ~s.reserve
            /\ s' = [s EXCEPT !.floor = 8, !.reserve = TRUE] /\ UNCHANGED mode
PPublish == /\ mode = "restart" /\ s.alive /\ s.oldCursor = 1 /\ (s.reserve \/ ~ReserveFirst)
            /\ s' = [s EXCEPT !.oldCursor = 2] /\ UNCHANGED mode
PCrash == /\ mode = "restart" /\ s.alive /\ s.oldCursor = 2
          /\ s' = [s EXCEPT !.alive = FALSE] /\ UNCHANGED mode
PRestart == /\ mode = "restart" /\ ~s.alive /\ ~s.restarted
            /\ s' = [s EXCEPT !.restarted = TRUE, !.nextSeq = s.floor]
            /\ UNCHANGED mode
PRecover == /\ mode = "restart" /\ s.restarted /\ ~s.recovered
            /\ s' = [s EXCEPT !.recovered = TRUE, !.nextSeq = @+1]
            /\ UNCHANGED mode
\* The integration model owns the cut to live delivery. This is the replay filter
\* for a client that arrives after recovery, with the terminal retained.
PReconnect == /\ mode = "restart" /\ s.recovered /\ ~s.connected
              /\ s' = [s EXCEPT !.connected = TRUE, !.delivered = (s.nextSeq > s.oldCursor)]
              /\ UNCHANGED mode

PTrim == /\ mode = "torn" /\ s.suffix /\ ~s.ack
         /\ s' = [s EXCEPT !.suffix = FALSE] /\ UNCHANGED mode
PAppend == /\ mode = "torn" /\ ~s.ack /\ (~s.suffix \/ ~TrimSuffix)
           /\ s' = [s EXCEPT !.ack = TRUE, !.terminal = ~s.suffix] /\ UNCHANGED mode

\* Two recovery contenders observe the same dead owner. Publish the claim and
\* the synthetic terminal together. A local remembered observation is not a claim.
PObserve(w) == /\ mode = "reapers" /\ ~s.terminal /\ w \notin s.deadRead
               /\ s' = [s EXCEPT !.deadRead = @ \cup {w}] /\ UNCHANGED mode
PClaimAppend(w) == /\ w \in s.deadRead \ s.done /\ (~s.terminal \/ ~SharedClaim)
                   /\ s' = [s EXCEPT !.terminal = TRUE, !.done = @ \cup {w}]
                   /\ UNCHANGED mode

PNext == PReplace \/ PSample \/ PAccept \/ PReserve \/ PPublish \/ PCrash \/ PRestart
         \/ PRecover \/ PReconnect \/ PTrim \/ PAppend
         \/ (\E w \in {1,2} : PObserve(w) \/ PClaimAppend(w)) \/ Done
PTypeOK == /\ mode \in PProfiles /\ s.gen \in 0..2 /\ s.off \in 0..3
           /\ s.file \in Seq(Rows) /\ s.readFile \in Seq(Rows) /\ s.seen \subseteq Rows
           /\ s.readN \in 0..2 /\ s.readGen \in 0..s.gen /\ s.tailGen \in 0..s.gen
           /\ s.done \subseteq s.deadRead /\ s.deadRead \subseteq {1,2}
           /\ s.floor \in {1,8} /\ s.oldCursor \in {1,2} /\ s.nextSeq \in 1..9
PReadCurrent == ~s.stale
PRotationDelivers == ~s.missed
PNoRepeatedRows == ~s.duplicate
PReconnectGetsTerminal == s.connected => s.delivered
PRepairParses == s.ack => s.terminal
POneSharedReap == Cardinality(s.done) <= 1
====
