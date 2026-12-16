---- MODULE RuntimeDiagnosticRing_ignoreReportThreshold ----
EXTENDS Naturals, Sequences

\* Assumption: The C mutex makes record and drain atomic. An event passes a
\* fixed level check. The host can read without the interpreter or the GIL.
Capacity == 2
MaxRecords == 4
\* Sizes include the newline but not the final NUL byte.
LogLine == 3
DropBytes == 2
RecordBytes(id) == IF id % 2 = 0 THEN 1 ELSE 2
RECURSIVE PrefixBytes(_, _)
PrefixBytes(s, n) == IF n = 0 THEN 0 ELSE PrefixBytes(s, n - 1) + RecordBytes(s[n])
VARIABLES enabled, serial, ring, drops, seen, offWrites, overflow, earlyReport
vars == <<enabled, serial, ring, drops, seen, offWrites, overflow, earlyReport>>

Init ==
    /\ enabled = FALSE
    /\ serial = 0
    /\ ring = <<>>
    /\ drops = 0
    /\ seen = <<>>
    /\ offWrites = FALSE
    /\ overflow = FALSE
    /\ earlyReport = FALSE

SetLogging ==
    /\ enabled' = ~enabled
    /\ UNCHANGED <<serial, ring, drops, seen, offWrites, overflow, earlyReport>>

Record ==
    /\ enabled
    /\ serial < MaxRecords
    /\ serial' = serial + 1
    /\ offWrites' = (offWrites \/ ~enabled)
    /\ IF Len(ring) = Capacity
          THEN /\ ring' = Append(Tail(ring), serial')
               /\ drops' = drops + 1
          ELSE /\ ring' = Append(ring, serial')
               /\ drops' = drops
    /\ UNCHANGED <<enabled, seen, overflow, earlyReport>>

\* cap includes the final NUL byte. C tests report eligibility against
\* LogLine, but tests ordinary records against their own lengths.
Drain(cap) ==
    LET report == IF drops > 0 THEN DropBytes ELSE 0
        take == CHOOSE n \in 0..Len(ring) :
            /\ (n = 0 \/ report + PrefixBytes(ring, n) + 1 <= cap)
            /\ (n = Len(ring) \/ report + PrefixBytes(ring, n + 1) + 1 > cap)
    IN /\ seen' = seen \o SubSeq(ring, 1, take)
       /\ ring' = SubSeq(ring, take + 1, Len(ring))
       /\ drops' = IF report > 0 THEN 0 ELSE drops
       /\ overflow' = (overflow \/ report + PrefixBytes(ring, take) + 1 > cap)
       /\ earlyReport' = (earlyReport \/ (report > 0 /\ cap <= LogLine))
       /\ UNCHANGED <<enabled, serial, offWrites>>

Next == SetLogging \/ Record \/ (\E cap \in 1..(2 * LogLine) : Drain(cap))

OffRecordsNothing == ~offWrites
RingIsBounded == Len(ring) <= Capacity
OnlyWholeRecordsThatFit == ~overflow
DropReportRequiresRoom == ~earlyReport
OldestFirst ==
    LET ordered == seen \o ring
    IN \A i, j \in 1..Len(ordered) : i < j => ordered[i] < ordered[j]
====
