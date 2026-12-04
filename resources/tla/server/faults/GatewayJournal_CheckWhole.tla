---- MODULE GatewayJournal_CheckWhole ----
EXTENDS Naturals, Sequences, FiniteSets

\* One SessionId. Row ids name journal records. A cursor names a local event.
CONSTANT Profiles
VARIABLES mode, s
vars == <<mode, s>>
Rows == 1..6
Synthetic == 5
Starts == {1, 3}
NoRow == 0
DeliveryRows == Rows \ {Synthetic}
Elems(q) == {q[i] : i \in 1..Len(q)}
HeadOf(q) == IF Len(q) = 0 THEN NoRow ELSE Head(q)
Max(a,b) == IF a > b THEN a ELSE b

StartFile(m) == CASE m = "normal" -> <<>>
                 [] m \in {"equal", "regrow", "cursor", "orphan", "torn"} -> <<1>>
                 [] m = "size" -> <<1,2>>
                 [] m = "short" -> <<1,2,6>>
                 [] OTHER -> <<>>
StartConsumed(m) == m \in {"equal", "regrow", "size", "short"}
StartOff(m) == IF StartConsumed(m) THEN Len(StartFile(m)) ELSE 0
AllocatedSeq == IF s.local < s.floor THEN s.floor + 1 ELSE s.local + 1

Init ==
    /\ mode \in Profiles
    /\ s = [file |-> StartFile(mode), suffix |-> (IF mode = "torn" THEN 4 ELSE NoRow),
             gen |-> 1, image |-> <<>>, phase |-> "idle", pending |-> NoRow,
             closed |-> {}, published |-> {}, acked |-> {}, timedOut |-> FALSE,
             offered |-> FALSE, earlyVisibility |-> FALSE,
             reader |-> "idle", sampledGen |-> 0, openGen |-> 0,
             openFile |-> <<>>, openSuffix |-> NoRow,
             tailGen |-> (IF StartConsumed(mode) THEN 1 ELSE 0), off |-> StartOff(mode),
             head |-> (IF StartConsumed(mode) THEN 1 ELSE NoRow),
             seen |-> (IF StartConsumed(mode) THEN Elems(StartFile(mode)) ELSE {}),
             badFence |-> FALSE, noLf |-> FALSE, wrongHeadOffset |-> FALSE, lostHead |-> FALSE, lostSize |-> FALSE,
             duplicate |-> FALSE, local |-> 4, localOrder |-> TRUE,
             alive |-> TRUE, floor |-> 0, oldCursor |-> 0,
             restarted |-> FALSE, claims |-> 0, recovered |-> FALSE,
             badCursor |-> FALSE]

RotateMode == mode \in {"normal", "equal", "regrow", "size", "short"}
RotationRow == CASE mode = "normal" -> 1 [] mode \in {"equal", "regrow"} -> 3 [] OTHER -> 4
\* The first row is copied only for a size rotation. The cap counts bytes:
\* the oldest files in "size" and "short" both exceed it in these profiles.
Rotation ==
    /\ RotateMode /\ ~s.offered /\ s.phase = "idle"
    /\ s' = [s EXCEPT !.offered = TRUE, !.pending = RotationRow, !.phase = "building"]
    /\ UNCHANGED mode

Stage ==
    /\ s.phase = "building"
    /\ s' = [s EXCEPT !.image = (IF mode \in {"size", "short"}
                                 THEN <<HeadOf(s.file), s.pending>> ELSE <<s.pending>>),
                      !.phase = "staged"]
    /\ UNCHANGED mode

CloseStage ==
    /\ s.phase = "staged"
    /\ s' = [s EXCEPT !.closed = @ \cup {s.pending}, !.phase = "closed"]
    /\ UNCHANGED mode

PublishStage ==
    /\ s.phase = "closed"
    /\ s' = [s EXCEPT !.file = s.image, !.gen = @+1, !.suffix = NoRow,
                      !.earlyVisibility = (@ \/ s.pending \notin s.closed),
                      !.published = @ \cup {s.pending}, !.phase = "published"]
    /\ UNCHANGED mode

\* One transient event skips the journal. Commit its range before it escapes.
Reserve ==
    /\ mode = "cursor" /\ s.alive /\ s.floor = 0
    /\ s' = [s EXCEPT !.floor = 8]
    /\ UNCHANGED mode

LocalPublish ==
    /\ mode = "cursor" /\ s.alive /\ s.oldCursor = 0 /\ s.floor > 0
    /\ s' = [s EXCEPT !.oldCursor = 2]
    /\ UNCHANGED mode

Crash ==
    /\ mode \in {"cursor", "orphan", "torn"} /\ s.alive
    /\ (mode # "cursor" \/ s.oldCursor > 0)
    /\ s' = [s EXCEPT !.alive = FALSE]
    /\ UNCHANGED mode

Restart ==
    /\ ~s.alive /\ ~s.restarted /\ s.reader = "idle"
    /\ s' = [s EXCEPT !.restarted = TRUE,
                      !.local = (Max(s.floor, 1)),
                      !.tailGen = 0, !.off = 0, !.head = NoRow]
    /\ UNCHANGED mode

\* The orphan's synthetic terminal can fail to enter the writer queue.
ClaimReap ==
    /\ s.restarted /\ s.phase = "idle" /\ s.claims < 2 /\ Synthetic \notin s.published
    /\ s.claims = 0
    /\ s' = [s EXCEPT !.claims = @+1, !.phase = "append", !.pending = Synthetic, !.timedOut = FALSE]
    /\ UNCHANGED mode

AppendOfferFailed ==
    /\ s.phase = "append" /\ mode = "orphan"
    /\ s' = [s EXCEPT !.phase = "idle", !.pending = NoRow, !.timedOut = TRUE]
    /\ UNCHANGED mode

\* complete-length! finds the last LF. A torn suffix is not part of the next row.
Trim ==
    /\ s.phase = "append" /\ s.suffix # NoRow
    /\ s' = [s EXCEPT !.suffix = NoRow]
    /\ UNCHANGED mode

AppendRow ==
    /\ s.phase = "append" /\ s.suffix = NoRow
    /\ s' = [s EXCEPT !.file = Append(@, IF s.suffix = NoRow THEN Synthetic ELSE s.suffix),
                      !.suffix = NoRow, !.phase = "appended"]
    /\ UNCHANGED mode

CloseAppend ==
    /\ s.phase = "appended"
    /\ s' = [s EXCEPT !.closed = @ \cup {s.pending}, !.published = @ \cup {s.pending},
                      !.phase = "published"]
    /\ UNCHANGED mode

\* Visibility is not receipt delivery. A wait can expire without cancelling a write.
Timeout ==
    /\ s.phase \notin {"idle", "append"} /\ ~s.timedOut /\ mode # "cursor"
    /\ s' = [s EXCEPT !.timedOut = TRUE]
    /\ UNCHANGED mode

Receipt ==
    /\ s.phase \in {"published"}
    /\ s' = [s EXCEPT !.acked = (IF s.timedOut THEN @ ELSE @ \cup {s.pending}),
                      !.phase = "idle", !.pending = NoRow]
    /\ UNCHANGED mode

RecoverLocal ==
    /\ s.claims > 0 /\ ~s.recovered /\ (s.timedOut \/ s.phase = "idle")
    /\ LET seq == AllocatedSeq IN
       s' = [s EXCEPT !.recovered = TRUE, !.local = seq,
                      !.localOrder = (@ /\ s.local < seq)]
    /\ UNCHANGED mode

Reconnect ==
    /\ mode = "cursor" /\ s.recovered /\ Synthetic \in s.acked
    /\ s' = [s EXCEPT !.badCursor = (@ \/ s.local <= s.oldCursor)]
    /\ UNCHANGED mode

\* read-journal! samples path identity, opens, then checks the path again.
\* A later replacement does not change the open image after that check.
Sample ==
    /\ s.reader = "idle" /\ Len(s.file) + (IF s.suffix = NoRow THEN 0 ELSE 1) > 0
    /\ s' = [s EXCEPT !.reader = "sampled", !.sampledGen = s.gen]
    /\ UNCHANGED mode

OpenImage ==
    /\ s.reader = "sampled"
    /\ s' = [s EXCEPT !.reader = "opened", !.openGen = s.gen,
                      !.openFile = s.file, !.openSuffix = s.suffix]
    /\ UNCHANGED mode

ConfirmImage ==
    /\ s.reader = "opened"
    /\ LET ok == s.sampledGen = s.gen IN
       s' = [s EXCEPT !.reader = (IF ok THEN "checked" ELSE "idle"),
                      !.badFence = (@ \/ (ok /\ s.sampledGen # s.openGen))]
    /\ UNCHANGED mode

Drain ==
    /\ s.reader = "checked"
    /\ LET head == HeadOf(s.openFile)
           completeLen == Len(s.openFile)
           len == completeLen + (IF s.openSuffix = NoRow THEN 0 ELSE 1)
           sameHead == s.head # NoRow /\ s.head = head
           rewritten == s.tailGen # s.sampledGen \/ s.head # head \/ s.off > len
           off == IF len = s.off /\ ~rewritten THEN s.off
                  ELSE IF rewritten THEN IF sameHead /\ s.off > 0 THEN 1 ELSE 0 ELSE s.off
           whole == IF len <= off THEN <<>> ELSE SubSeq(s.openFile, off+1, completeLen)
           acceptSuffix == s.openSuffix # NoRow /\ off < len
           ordered == IF acceptSuffix THEN Append(whole, s.openSuffix) ELSE whole
           got == Elems(ordered) \cap DeliveryRows
           changedHead == mode \in {"equal", "regrow"} /\ head = 3
           keptHead == IF completeLen = 2 THEN mode \in {"size", "short"} /\ s.openFile[2] = 4 ELSE FALSE
       IN s' = [s EXCEPT !.reader = "idle", !.off = Max(off, completeLen),
                      !.tailGen = s.sampledGen, !.head = head, !.seen = @ \cup got,
                      !.noLf = (@ \/ acceptSuffix),
                      !.wrongHeadOffset = (@ \/ (changedHead /\ completeLen > s.off /\ s.head # head /\ off > 0)),
                      !.lostHead = (@ \/ (mode = "equal" /\ changedHead /\ 3 \notin (s.seen \cup got))),
                      !.lostSize = (@ \/ (keptHead /\ (s.openGen = 2) /\ 4 \notin got /\ s.tailGen # s.openGen)),
                      !.duplicate = (@ \/ (got \cap s.seen \cap Starts # {} /\ RotateMode)),
                      !.local = @ + Cardinality(got)]
    /\ UNCHANGED mode

\* A later append can grow the replacement before the first drain of its generation.
Regrow ==
    /\ mode = "regrow" /\ s.gen = 2 /\ s.phase = "idle" /\ s.file = <<3>>
    /\ s' = [s EXCEPT !.file = Append(@, 4)]
    /\ UNCHANGED mode

Next == Rotation \/ Stage \/ Regrow \/ CloseStage \/ PublishStage \/ Reserve \/ LocalPublish
     \/ Crash \/ Restart \/ ClaimReap \/ AppendOfferFailed \/ Trim \/ AppendRow
     \/ CloseAppend \/ Timeout \/ Receipt \/ RecoverLocal \/ Reconnect
     \/ Sample \/ OpenImage \/ ConfirmImage \/ Drain \/ UNCHANGED vars

TypeOK ==
    /\ mode \in Profiles /\ s.file \in Seq(Rows) /\ s.image \in Seq(Rows)
    /\ s.phase \in {"idle", "building", "staged", "closed", "published", "append", "appended"}
    /\ s.reader \in {"idle", "sampled", "opened", "checked"}
    /\ s.gen \in 1..2 /\ s.tailGen \in 0..s.gen /\ s.off \in 0..3 /\ s.claims \in 0..2
    /\ s.suffix \in Rows \cup {NoRow} /\ s.pending \in Rows \cup {NoRow}
    /\ s.acked \subseteq Rows /\ s.seen \subseteq Rows /\ s.local \in Nat
NoPartialDelivery == ~s.noLf
LocalOrder == s.localOrder
NoSkipChangedHead == ~s.wrongHeadOffset
OneLocalReap == s.claims <= 1
ReceiptAfterClose == s.acked \subseteq s.closed
ReceiptAfterPublish == s.acked \subseteq s.published
ClosedBeforePublish == ~s.earlyVisibility
ReadMatchesGeneration == ~s.badFence
DetectEqualLengthRewrite == ~s.lostHead
NoSizeRotationHole == ~s.lostSize
NoDuplicateStart == ~s.duplicate
NoSilentCursorReuse == ~s.badCursor
RecoveredTerminalIsParseable == (mode = "torn" /\ Synthetic \in s.acked) => Synthetic \in Elems(s.file)

\* PROPOSAL only: the current claim is local. This check is about a shared claim.
PInit == /\ mode \in Profiles /\ s = [read |-> {}, committed |-> {}]
PObserve(w) == /\ w \notin s.read /\ s.committed = {}
               /\ s' = [s EXCEPT !.read = @ \cup {w}] /\ UNCHANGED mode
PCommit(w) == /\ w \in s.read \ s.committed /\ s.committed = {}
              /\ s' = [s EXCEPT !.committed = @ \cup {w}] /\ UNCHANGED mode
PNext == (\E w \in {1,2} : PObserve(w) \/ PCommit(w)) \/ UNCHANGED vars
POneSharedReap == Cardinality(s.committed) <= 1
====
