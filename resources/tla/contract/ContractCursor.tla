---- MODULE ContractCursor ----
EXTENDS Naturals, Sequences

\* Gateway to SDK, TUI and Companion cursor hand-off. See ContractCursor.md.
\* GatewayReplay supplies the retained, ordered full replay used here.
CONSTANT Scenarios, Head, Attempts
VARIABLES scenario, client, attempt, phase, cursor, effective, nextSeq, delivered, faulted
vars == <<scenario, client, attempt, phase, cursor, effective, nextSeq, delivered, faulted>>

Init == /\ scenario \in Scenarios
        /\ client \in IF scenario = "foreign" THEN {"sdk"}
                       ELSE IF scenario = "failure" THEN {"tui", "companion", "engine"}
                       ELSE IF scenario = "fleet" THEN {"companion"}
                       ELSE {"sdk", "tui", "companion"}
        /\ attempt = 0 /\ phase = "closed" /\ faulted = FALSE
        /\ cursor = CASE scenario = "rewind" -> Head + 1
                         [] scenario = "resume" -> 1
                         [] OTHER -> 0
        /\ delivered = IF scenario = "resume" THEN <<1>> ELSE <<>>
        /\ effective = 0 /\ nextSeq = 1

\* The first rewind uses a retained running turn starting at cursor 0.
Open == /\ phase = "closed" /\ attempt < Attempts
        /\ effective' = IF cursor > Head THEN 0 ELSE cursor
        /\ nextSeq' = effective' + 1 /\ attempt' = attempt + 1 /\ phase' = "ready"
        /\ UNCHANGED <<scenario, client, cursor, delivered, faulted>>

\* A ready frame has a numeric cursor and no seq. Without a reset the
\* TUI has no seq to use and keeps its cursor.
TuiReset(frame) == frame.kind = "subscription.ready" /\ frame.cursor \in Nat
Echo == /\ phase = "ready"
        /\ LET frame == [kind |-> "subscription.ready", cursor |-> effective]
           IN cursor' = IF client = "tui"
                        THEN IF TuiReset(frame) THEN frame.cursor ELSE cursor
                        ELSE frame.cursor
        /\ phase' = "echoed"
        /\ UNCHANGED <<scenario, client, attempt, effective, nextSeq, delivered, faulted>>

\* On an ahead cursor, the server sends a gap at the effective cursor too.
\* The control frame does not count as a session event in delivered.
FinishControl == /\ phase = "echoed"
                 /\ cursor' = IF scenario = "rewind" /\ attempt = 1 THEN effective ELSE cursor
                 /\ phase' = "open"
                 /\ UNCHANGED <<scenario, client, attempt, effective, nextSeq, delivered, faulted>>

FleetFrame == /\ phase = "open" /\ scenario = "fleet"
              /\ LET scope == "fleet"
                 IN cursor' = IF scope # "fleet" THEN Head + 1 ELSE cursor
              /\ UNCHANGED <<scenario, client, attempt, phase, effective, nextSeq, delivered, faulted>>

ForeignFrame == /\ phase = "open" /\ scenario = "foreign"
                /\ LET SessionId == 1
                       eventSessionId == 2
                   IN IF eventSessionId # SessionId
                      THEN /\ phase' = "rejected" /\ UNCHANGED <<cursor, delivered>>
                      ELSE IF 1 > cursor
                           THEN /\ phase' = "foreignDelivered"
                                /\ cursor' = 1 /\ delivered' = Append(delivered, 1)
                           ELSE UNCHANGED <<phase, cursor, delivered>>
                /\ UNCHANGED <<scenario, client, attempt, effective, nextSeq, faulted>>

\* A normal callback returns for TUI and Companion. SDK yields the frame.
Receive == /\ phase = "open" /\ nextSeq <= Head
           /\ LET accept == client # "sdk" \/ nextSeq > cursor
              IN /\ cursor' = IF nextSeq > cursor THEN nextSeq ELSE cursor
                 /\ delivered' = IF accept THEN Append(delivered, nextSeq) ELSE delivered
           /\ nextSeq' = nextSeq + 1
           /\ UNCHANGED <<scenario, client, attempt, phase, effective, faulted>>

\* A thrown callback stops delivery on this attempt without moving the cursor.
HandlerThrows == /\ phase = "open" /\ scenario = "failure" /\ ~faulted /\ nextSeq <= Head
                 /\ phase' = IF attempt < Attempts THEN "closed" ELSE "stopped"
                 /\ faulted' = TRUE
                 /\ UNCHANGED <<scenario, client, attempt, cursor, effective, nextSeq, delivered>>

Disconnect == /\ phase = "open" /\ attempt < Attempts
              /\ phase' = "closed"
              /\ UNCHANGED <<scenario, client, attempt, cursor, effective, nextSeq, delivered, faulted>>
Complete == /\ phase = "open" /\ nextSeq > Head
            /\ phase' = "complete"
            /\ UNCHANGED <<scenario, client, attempt, cursor, effective, nextSeq, delivered, faulted>>
Done == /\ phase \in {"complete", "rejected", "foreignDelivered", "stopped"}
        /\ UNCHANGED vars
Next == Open \/ Echo \/ FinishControl \/ FleetFrame \/ ForeignFrame \/ Receive
        \/ HandlerThrows \/ Disconnect \/ Complete \/ Done

ReadyEchoApplied == phase = "echoed" => cursor = effective
FleetCursorIsolated == scenario = "fleet" => cursor <= Head
ForeignSessionRejected == phase # "foreignDelivered"
AcknowledgedPrefix == (phase \in {"echoed", "open", "complete", "closed", "stopped"}
                       /\ (attempt > 0 \/ scenario # "rewind")) =>
                         /\ cursor = Len(delivered)
                         /\ \A i \in 1..Len(delivered) : delivered[i] = i
CompleteReplay == phase = "complete" => Len(delivered) = Head
====
