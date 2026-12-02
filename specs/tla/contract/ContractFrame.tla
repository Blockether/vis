---- MODULE ContractFrame ----
EXTENDS Integers

\* One valid SSE frame at the byte limit. See ContractFrame.md.
CONSTANT Cap, Cuts
VARIABLES input, reader, cuts, phase, frame, accepted

Kinds == {"session.title_updated", "subscription.ready", "event.elided"}
Absent == -1
Sizes == (Cap - 1)..(Cap + 1)
Routing(kind, scope) == [seq |-> IF kind = "subscription.ready" THEN Absent ELSE 2,
                         cursor |-> IF kind = "subscription.ready" THEN 1 ELSE Absent,
                         scope |-> scope,
                         SessionId |-> 1]
Sequence(routing) == IF routing.seq = Absent THEN routing.cursor ELSE routing.seq
SseId(routing) == IF routing.scope = "fleet" THEN Absent ELSE Sequence(routing)
CanWrite(size) == size <= Cap

Init == /\ \E kind \in Kinds, scope \in {"session", "fleet"}, size \in Sizes,
               bigOptionalRef \in BOOLEAN :
              /\ scope = "fleet" => kind = "session.title_updated"
              /\ (kind = "event.elided" /\ size > Cap) => bigOptionalRef
              /\ bigOptionalRef => size > Cap
              /\ input = [kind |-> kind, routing |-> Routing(kind, scope), size |-> size,
                           bigOptionalRef |-> bigOptionalRef,
                           reason |-> IF kind = "event.elided" THEN "replay_unavailable" ELSE "none"]
        /\ reader \in {"tui", "companion", "sdk"}
        /\ cuts \in Cuts /\ phase = "input" /\ frame = "none" /\ accepted = FALSE

\* Current marker fields include routing. An oversized ready becomes an
\* elision with the same explicit cursor and a seq derived from that cursor.
MarkerRouting == [input.routing EXCEPT !.seq = Sequence(input.routing)]
UseOldMarker == input.kind = "event.elided"
Elide == LET markerSize == IF input.bigOptionalRef THEN Cap + 1 ELSE 256
         IN [kind |-> "event.elided", routing |-> IF UseOldMarker THEN input.routing ELSE MarkerRouting,
             size |-> IF CanWrite(markerSize) THEN markerSize ELSE 256,
             reason |-> IF UseOldMarker THEN input.reason ELSE "frame_size",
             id |-> SseId(MarkerRouting)]

\* The gateway counts the encoded bytes, including newlines, before it writes.
Encode == /\ phase = "input"
          /\ frame' = IF CanWrite(input.size)
                      THEN [kind |-> input.kind, routing |-> input.routing, size |-> input.size,
                            reason |-> input.reason, id |-> SseId(input.routing)]
                      ELSE Elide
          /\ phase' = "wire"
          /\ UNCHANGED <<input, reader, cuts, accepted>>

\* SDK feed charges one extra byte per cut inside a line. Each newline
\* also costs one, which is correct for the LF frames the gateway emits.
Decode == /\ phase = "wire"
          /\ accepted' = (reader # "sdk" \/ frame.size + cuts <= Cap)
          /\ phase' = "read"
          /\ UNCHANGED <<input, reader, cuts, frame>>
Done == /\ phase = "read"
        /\ UNCHANGED <<input, reader, cuts, frame, phase, accepted>>
Next == Encode \/ Decode \/ Done

BoundedWrites == phase # "input" => frame.size <= Cap
FleetHasNoResumeId == phase # "input" /\ frame.routing.scope = "fleet" => frame.id = Absent
PreserveElisionReason == phase # "input" /\ input.kind = "event.elided" => frame.reason = input.reason
RoutingSurvivesElision == phase # "input" /\ frame.kind = "event.elided" =>
    /\ frame.routing.SessionId = input.routing.SessionId
    /\ frame.routing.scope = input.routing.scope
    /\ frame.routing.seq = Sequence(input.routing)
    /\ frame.routing.cursor = input.routing.cursor
BoundedFrameReadable == phase = "read" /\ frame.size <= Cap => accepted
====
