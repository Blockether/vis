---- MODULE McpStdio ----
EXTENDS Naturals

\* One server name in one selected pool of one gateway. See McpStdio.md.
\* JailOwnerReap: each ManagedLaunch returns a handle for one child generation.
\* JailArtifact: JailGeneration is fixed in the gateway process.
\* JailEgress: nil policy has no added confinement, OwnerRecord, or proxy grant.
CONSTANTS Generations, Scoped, Profiles, DropGuard, DrainFair, PollFair
VARIABLES profile, wanted, killed, disconnect, slot, seen, clearing, lock, lookup, child, faults
vars == <<profile, wanted, killed, disconnect, slot, seen, clearing, lock, lookup, child, faults>>

Null == 0
Revisions == 1..2
Handle == Generations \union {Null}
NoClear == "idle"
ClearPhases == {NoClear, "snapshot", "noKey", "key"}
Stages == {"free", "hello", "ready", "settled", "retire", "closing", "stdinClosed", "stop",
           "retry", "retryClosing", "retryReady", "retried"}
Streams == {"none", "open", "eof", "scan", "remove", "offer", "finish", "drained"}
Readers == {"none", "read", "reply", "eof"}
Calls == {"idle", "held", "checked", "registered", "sent", "waiting", "closed",
          "writeError", "failedSent", "reply", "streamError", "timeout"}
Terminal == {"closed", "writeError", "failedSent", "reply", "streamError", "timeout"}
Delivery == {"none", "replyClaim", "replyOffer", "eofClaim", "eofOffer"}
Faults == {"refusedPublish", "deadPublish", "uncheckedWinner", "wrongAdopt", "deadAdopt",
           "deadReturn", "deadExistingReturn", "stopBeforeDrain", "wrongReturn", "staleReconcile", "staleEnsure", "closedAdmission",
           "lateConfigPublish", "replyWonClose", "drainWonClose"}
EmptyChild == [rev |-> Null, stage |-> "free", stream |-> "none", running |-> FALSE,
               ret |-> Null, waitClose |-> Null, call |-> "idle", pending |-> FALSE,
               delivery |-> "none", reader |-> "none"]
Opened(rev) == [EmptyChild EXCEPT !.rev = rev, !.stage = "hello",
                                  !.stream = "open", !.reader = "read", !.running = TRUE]
EmptyLock == [owner |-> Null, permit |-> FALSE, winner |-> "notChecked"]
EmptyLookup == [phase |-> "idle", rev |-> Null, handle |-> Null]

Init == /\ profile \in Profiles
        /\ wanted = 1 /\ killed = FALSE /\ disconnect = FALSE
        /\ slot = Null /\ seen = Null /\ clearing = NoClear
        /\ lock = EmptyLock /\ lookup = EmptyLookup
        /\ child = [g \in Generations |-> EmptyChild] /\ faults = {}

Stopping(g) == child[g].stage \in {"closing", "stdinClosed", "stop", "retryClosing", "retryReady", "retried"}
CloseFinished(g) == child[g].stage \in {"stop", "retryReady", "retried"}
StdinClosed(g) == child[g].stage = "stdinClosed" \/ CloseFinished(g)
Closed(g) == child[g].stream # "open" \/ Stopping(g)
Live(g) == child[g].running /\ ~Closed(g)
Accept(rev) == wanted = rev /\ (Scoped \/ ~killed)
Free(g) == child[g].stage = "free" /\ \A h \in Generations : h < g => child[h].stage # "free"
Wire == profile \in {"wire", "handoff"}
Pool == ~Wire
Handoff == profile = "handoff"
HasEdit == profile = "edit" \/ Handoff
HasClear == profile = "stop" /\ Scoped

\* foundation/mcp/core.clj:1016-1034,1067-1083,1146-1156,1158-1189,1223-1227. Config precedes disconnect.
Edit(rev) == /\ HasEdit /\ wanted = 1 /\ rev # wanted
             /\ IF Handoff THEN (rev = 2 /\ child[1].call = "waiting") ELSE TRUE
             /\ wanted' = rev /\ disconnect' = ~Scoped
             /\ UNCHANGED <<profile, killed, slot, seen, clearing, lock, lookup, child, faults>>

Kill == /\ profile = "stop" /\ ~Scoped /\ ~killed
        /\ killed' = TRUE /\ disconnect' = TRUE
        /\ UNCHANGED <<profile, wanted, slot, seen, clearing, lock, lookup, child, faults>>

\* core.clj:731-742. Remove the in-memory spec and detach under one monitor.
Clear == /\ HasClear /\ wanted # Null /\ clearing = NoClear
         /\ IF DropGuard = "clearMonitor"
               THEN /\ wanted' = Null /\ clearing' = "snapshot" /\ UNCHANGED <<slot, child>>
               ELSE /\ lock = EmptyLock /\ wanted' = Null /\ slot' = Null /\ clearing' = NoClear
                    /\ child' = IF slot = Null THEN child ELSE [child EXCEPT ![slot].stage = "retire"]
         /\ UNCHANGED <<profile, killed, disconnect, seen, lock, lookup, faults>>

SnapshotClearKeys == /\ clearing = "snapshot"
                     /\ clearing' = IF slot = Null THEN "noKey" ELSE "key"
                     /\ UNCHANGED <<profile, wanted, killed, disconnect, slot, seen, lock, lookup, child, faults>>

FinishSplitClear == /\ clearing \in {"noKey", "key"} /\ clearing' = NoClear
                    /\ LET detach == clearing = "key" /\ slot # Null IN
                         /\ slot' = IF detach THEN Null ELSE slot
                         /\ child' = IF detach THEN [child EXCEPT ![slot].stage = "retire"] ELSE child
                    /\ UNCHANGED <<profile, wanted, killed, disconnect, seen, lock, lookup, faults>>

\* core.clj:456-467,629-645. The requested spec and pool snapshot are separate.
ReadSpec == /\ lookup = EmptyLookup /\ wanted # Null /\ Accept(wanted)
            /\ IF Wire THEN
                   IF wanted = 1 THEN Free(1)
                   ELSE (Handoff /\ Free(2) /\ (slot = Null \/ Scoped))
                ELSE TRUE
            /\ lookup' = [EmptyLookup EXCEPT !.phase = "spec", !.rev = wanted]
            /\ UNCHANGED <<profile, wanted, killed, disconnect, slot, seen, clearing, lock, child, faults>>

ReadSlot == /\ lookup.phase = "spec"
            /\ lookup' = [lookup EXCEPT !.phase = IF slot = Null THEN "spawn" ELSE "entry",
                                     !.handle = slot]
            /\ UNCHANGED <<profile, wanted, killed, disconnect, slot, seen, clearing, lock, child, faults>>

CheckExisting == /\ lookup.phase = "entry"
                 /\ LET g == lookup.handle
                    IN lookup' = [lookup EXCEPT !.phase =
                          IF child[g].rev = lookup.rev /\ Live(g) THEN "reuse" ELSE "evict"]
                 /\ UNCHANGED <<profile, wanted, killed, disconnect, slot, seen, clearing, lock, child, faults>>

\* core.clj:456-471. Only the pool read, not the spawn, saw an empty slot.
Begin(g) == /\ lookup.phase = "spawn" /\ Free(g)
            /\ IF Wire THEN (slot = Null /\ g = lookup.rev) ELSE TRUE
            /\ child' = [child EXCEPT ![g] = Opened(lookup.rev)]
            /\ lookup' = EmptyLookup
            /\ UNCHANGED <<profile, wanted, killed, disconnect, slot, seen, clearing, lock, faults>>

\* core.clj:463-467. The recursive ensure keeps the old spec and waits for close.
ResumeLookup == /\ lookup.phase = "afterClose"
                /\ IF lookup.handle = Null THEN TRUE ELSE CloseFinished(lookup.handle)
                /\ lookup' = [lookup EXCEPT !.phase = "spec", !.handle = Null]
                /\ UNCHANGED <<profile, wanted, killed, disconnect, slot, seen, clearing, lock, child, faults>>

\* client.clj:1648-1673,1724-1746. Close returns before the legacy spawn.
ChooseLegacy(g) == /\ profile = "life" /\ child[g].stage = "hello" /\ ~Live(g)
                   /\ child' = [child EXCEPT ![g].stage = "retry"]
                   /\ UNCHANGED <<profile, wanted, killed, disconnect, slot, seen, clearing, lock, lookup, faults>>

RetryLegacy(g, h) == /\ child[g].stage = "retryReady" /\ Free(h)
                     /\ child' = [child EXCEPT ![g].stage = "retried", ![h] = Opened(child[g].rev)]
                     /\ UNCHANGED <<profile, wanted, killed, disconnect, slot, seen, clearing, lock, lookup, faults>>

Handshake(g) == /\ child[g].stage = "hello" /\ Live(g)
                /\ child' = [child EXCEPT ![g].stage = "ready"]
                /\ UNCHANGED <<profile, wanted, killed, disconnect, slot, seen, clearing, lock, lookup, faults>>

FailHandshake(g) == /\ profile = "life" /\ child[g].stage = "hello"
                    /\ child' = [child EXCEPT ![g].stage = "retire"]
                    /\ UNCHANGED <<profile, wanted, killed, disconnect, slot, seen, clearing, lock, lookup, faults>>

\* The eligibility read and managed writes and deletes take the pool monitor
\* (core.clj:499-507,1016-1034,1067-1083). The model permits Edit during
\* publication. The managed code does not permit that order.
CheckAccept(g) == /\ child[g].stage = "ready" /\ lock = EmptyLock
                  /\ lock' = [EmptyLock EXCEPT !.owner = g, !.permit = Accept(child[g].rev)]
                  /\ UNCHANGED <<profile, wanted, killed, disconnect, slot, seen, clearing, lookup, child, faults>>

CheckWinner(g) == /\ lock.owner = g /\ lock.winner = "notChecked"
                  /\ (lock.permit \/ DropGuard = "accept")
                  /\ lock' = [lock EXCEPT !.winner = IF slot = Null THEN "absent"
                                                   ELSE IF child[slot].rev # child[g].rev THEN "different" ELSE IF Live(slot) THEN "live" ELSE "dead"]
                  /\ UNCHANGED <<profile, wanted, killed, disconnect, slot, seen, clearing, lookup, child, faults>>

\* core.clj:499-507. The sampled decision is stable, but the child can die.
Publish(g) ==
    /\ lock.owner = g
    /\ lock' = EmptyLock
    /\ IF ~lock.permit /\ DropGuard # "accept"
       THEN /\ child' = [child EXCEPT ![g].stage = "retire"]
            /\ UNCHANGED <<slot, faults>>
       ELSE /\ lock.winner # "notChecked"
            /\ IF lock.winner = "live" \/ (lock.winner = "dead" /\ DropGuard = "winnerLive")
                           \/ (lock.winner = "different" /\ DropGuard = "winnerSpec" /\ Live(slot))
               THEN /\ child' = [child EXCEPT ![g].stage = "retire", ![g].ret = slot, ![g].waitClose = g]
                    /\ faults' = faults
                          \union (IF lock.winner = "dead" THEN {"uncheckedWinner"} ELSE {})
                          \union (IF Live(slot) THEN {} ELSE {"deadAdopt"})
                          \union (IF child[slot].rev = child[g].rev THEN {} ELSE {"wrongAdopt"})
                    /\ UNCHANGED slot
               ELSE IF ~Live(g) /\ DropGuard # "candidateLive"
                    THEN /\ child' = [child EXCEPT ![g].stage = "retire"]
                         /\ UNCHANGED <<slot, faults>>
                    ELSE /\ slot' = g
                         /\ child' = [h \in Generations |->
                         IF h = g THEN [child[h] EXCEPT !.stage = "settled", !.ret = g, !.waitClose = slot]
                         ELSE IF h = slot THEN [child[h] EXCEPT !.stage = "retire"]
                         ELSE child[h]]
                         /\ faults' = faults
                          \union (IF lock.permit THEN {} ELSE {"refusedPublish"})
                          \union (IF Accept(child[g].rev) THEN {} ELSE {"lateConfigPublish"})
                          \union (IF Live(g) THEN {} ELSE {"deadPublish"})
    /\ UNCHANGED <<profile, wanted, killed, disconnect, seen, clearing, lookup>>

\* core.clj:456-461,509-517. Recheck under the pool monitor before return.
CanReturn(g, rev, live) == Accept(rev) /\ g = slot /\ live
ReturnFaults(g, rev) ==
    faults \union (IF Live(g) THEN {} ELSE {"deadReturn"})
           \union (IF child[g].rev = rev THEN {} ELSE {"wrongReturn"})

ReturnExisting == /\ lookup.phase = "reuse" /\ lock = EmptyLock
                  /\ LET g == lookup.handle
                         canReturn == CanReturn(g, lookup.rev, Live(g) \/ DropGuard = "existingReturn")
                     IN /\ child' = IF canReturn /\ Wire /\ child[g].call = "idle"
                                    THEN [child EXCEPT ![g].call = "held"] ELSE child
                        /\ faults' = IF canReturn /\ ~Live(g) THEN faults \union {"deadExistingReturn"} ELSE faults
                  /\ lookup' = EmptyLookup
                  /\ UNCHANGED <<profile, wanted, killed, disconnect, slot, seen, clearing, lock>>

ReturnConnected(g) == /\ child[g].ret # Null /\ lock = EmptyLock
                      /\ IF child[g].waitClose = Null THEN TRUE ELSE CloseFinished(child[g].waitClose)
                      /\ LET h == child[g].ret
                             canReturn == CanReturn(h, child[g].rev, Live(h) \/ DropGuard = "freshReturn")
                         IN /\ child' = [child EXCEPT ![h].call = IF canReturn /\ Wire /\ @ = "idle" THEN "held" ELSE @,
                                                      ![g].ret = Null, ![g].waitClose = Null]
                            /\ faults' = IF canReturn THEN ReturnFaults(h, child[g].rev) ELSE faults
                      /\ UNCHANGED <<profile, wanted, killed, disconnect, slot, seen, clearing, lock, lookup>>

Invalid(g) == ~Live(g) \/ (~Scoped /\ (killed \/ child[g].rev # wanted))

\* core.clj:664-679. Save the observed entry and the invalid decision.
ObserveInvalid == /\ profile = "life" /\ seen = Null /\ slot # Null /\ Invalid(slot)
                  /\ seen' = slot
                  /\ UNCHANGED <<profile, wanted, killed, disconnect, slot, clearing, lock, lookup, child, faults>>

\* core.clj:419-432,456-467,664-679. Under the publication monitor,
\* health and ensure compare the observed entry with the current one.
\* A generation index represents entry identity; an operator names the key.
Drop(source) ==
    /\ lock = EmptyLock
    /\ CASE source = "health" -> seen # Null
         [] source = "ensure" -> lookup.phase = "evict"
         [] OTHER -> disconnect
    /\ LET matches == CASE source = "health" -> seen = slot \/ DropGuard = "healthIdentity"
                         [] source = "ensure" -> lookup.handle = slot \/ DropGuard = "ensureIdentity"
                         [] OTHER -> TRUE
           eligible == IF source = "ensure" THEN Accept(lookup.rev) ELSE TRUE
           detached == IF matches /\ eligible THEN slot ELSE Null
       IN /\ slot' = IF detached = Null THEN slot ELSE Null
          /\ lookup' = IF source = "ensure" THEN
                           IF eligible THEN [lookup EXCEPT !.phase = "afterClose", !.handle = detached]
                           ELSE EmptyLookup
                       ELSE lookup
          /\ child' = IF detached = Null THEN child ELSE [child EXCEPT ![detached].stage = "retire"]
          /\ faults' = faults \union
                (IF detached = Null THEN {}
                 ELSE IF source = "health" /\ seen # detached THEN {"staleReconcile"}
                 ELSE IF source = "ensure" /\ lookup.handle # detached THEN {"staleEnsure"} ELSE {})
    /\ seen' = IF source = "health" THEN Null ELSE seen
    /\ disconnect' = IF source = "operator" THEN FALSE ELSE disconnect
    /\ UNCHANGED <<profile, wanted, killed, clearing, lock>>

\* client.clj:797-823,868-872. Close the captured child outside the pool monitor.
BeginClose(g) == /\ child[g].stage \in {"retire", "retry"}
                 /\ child' = [child EXCEPT ![g].stage = IF @ = "retry" THEN "retryClosing" ELSE "closing",
                                           ![g].stream = IF @ = "open" THEN IF Wire THEN "scan" ELSE "drained" ELSE @]
                 /\ UNCHANGED <<profile, wanted, killed, disconnect, slot, seen, clearing, lock, lookup, faults>>

CloseStdin(g) == /\ Wire /\ child[g].stage = "closing"
                 /\ (child[g].stream = "drained" \/ DropGuard = "stopBeforeDrain")
                 /\ child' = [child EXCEPT ![g].stage = "stdinClosed"]
                 /\ faults' = IF child[g].stream # "drained" THEN faults \union {"stopBeforeDrain"} ELSE faults
                 /\ UNCHANGED <<profile, wanted, killed, disconnect, slot, seen, clearing, lock, lookup>>

FinishClose(g) == /\ IF Wire THEN child[g].stage = "stdinClosed"
                     ELSE child[g].stage \in {"closing", "retryClosing"}
                  /\ child' = [child EXCEPT ![g].stage = IF @ = "retryClosing" THEN "retryReady" ELSE "stop"]
                  /\ UNCHANGED <<profile, wanted, killed, disconnect, slot, seen, clearing, lock, lookup, faults>>

Exit(g) == /\ child[g].running
           /\ child' = [child EXCEPT ![g].running = FALSE]
           /\ UNCHANGED <<profile, wanted, killed, disconnect, slot, seen, clearing, lock, lookup, faults>>

\* client.clj:846-862. One reader must offer a claimed reply before it can see EOF.
MarkEOF(g) == /\ child[g].reader = "read"
              /\ child' = [child EXCEPT ![g].reader = "eof",
                                         ![g].stream = IF @ = "open" THEN IF Wire THEN "eof" ELSE "drained" ELSE @]
              /\ UNCHANGED <<profile, wanted, killed, disconnect, slot, seen, clearing, lock, lookup, faults>>

CloseRead(g) == /\ child[g].stream = "eof"
                /\ child' = [child EXCEPT ![g].stream = "scan"]
                /\ UNCHANGED <<profile, wanted, killed, disconnect, slot, seen, clearing, lock, lookup, faults>>

\* client.clj:703-706. At most one key is visible to the weakly consistent walk.
ScanPending(g) == /\ child[g].stream = "scan"
                  /\ child' = [child EXCEPT ![g].stream = IF child[g].pending THEN "remove" ELSE "finish"]
                  /\ UNCHANGED <<profile, wanted, killed, disconnect, slot, seen, clearing, lock, lookup, faults>>

CloseClaimRace(g) == /\ child[g].stage = "closing" /\ child[g].stream = "remove"
                     /\ child[g].reader = "reply" /\ child[g].pending

RemoveEOF(g) == /\ child[g].stream = "remove"
                /\ child' = [child EXCEPT ![g].stream = IF child[g].pending THEN "offer" ELSE "finish",
                                           ![g].delivery = IF child[g].pending THEN "eofClaim" ELSE @,
                                           ![g].pending = FALSE]
                /\ faults' = IF CloseClaimRace(g) THEN faults \union {"drainWonClose"} ELSE faults
                /\ UNCHANGED <<profile, wanted, killed, disconnect, slot, seen, clearing, lock, lookup>>

OfferEOF(g) == /\ child[g].stream = "offer"
               /\ child' = [child EXCEPT ![g].stream = "finish", ![g].delivery = "eofOffer"]
               /\ UNCHANGED <<profile, wanted, killed, disconnect, slot, seen, clearing, lock, lookup, faults>>

FinishSweep(g) == /\ child[g].stream = "finish"
                  /\ child' = [child EXCEPT ![g].stream = "drained"]
                  /\ UNCHANGED <<profile, wanted, killed, disconnect, slot, seen, clearing, lock, lookup, faults>>

Drain(g) == CloseRead(g) \/ ScanPending(g) \/ RemoveEOF(g) \/ OfferEOF(g) \/ FinishSweep(g)

\* client.clj:703-708,720-724. Share the pending monitor with drain admission close.
CheckOpen(g) == /\ child[g].call = "held"
                /\ LET admitted == ~Closed(g) \/ DropGuard = "closed" IN
                    /\ child' = [child EXCEPT ![g].call = IF ~admitted THEN "closed"
                            ELSE IF DropGuard = "pendingMonitor" THEN "checked" ELSE "registered",
                            ![g].pending = admitted /\ DropGuard # "pendingMonitor"]
                    /\ faults' = IF Closed(g) /\ admitted THEN faults \union {"closedAdmission"} ELSE faults
                /\ UNCHANGED <<profile, wanted, killed, disconnect, slot, seen, clearing, lock, lookup>>

Register(g) == /\ child[g].call = "checked"
               /\ child' = [child EXCEPT ![g].call = "registered", ![g].pending = TRUE]
               /\ UNCHANGED <<profile, wanted, killed, disconnect, slot, seen, clearing, lock, lookup, faults>>

\* client.clj:730-738,834-841. Bytes can reach the child before flush returns.
Emit(g) == /\ child[g].call = "registered" /\ child[g].running /\ ~StdinClosed(g)
           /\ child' = [child EXCEPT ![g].call = "sent"]
           /\ UNCHANGED <<profile, wanted, killed, disconnect, slot, seen, clearing, lock, lookup, faults>>

Flush(g) == /\ child[g].call = "sent"
            /\ child' = [child EXCEPT ![g].call = "waiting"]
            /\ UNCHANGED <<profile, wanted, killed, disconnect, slot, seen, clearing, lock, lookup, faults>>

WriteError(g) == /\ child[g].call \in {"registered", "sent"}
                 /\ (~child[g].running \/ StdinClosed(g))
                 /\ child' = [child EXCEPT ![g].call = IF @ = "sent" THEN "failedSent" ELSE "writeError"]
                 /\ UNCHANGED <<profile, wanted, killed, disconnect, slot, seen, clearing, lock, lookup, faults>>

\* client.clj:696-706,846-870. Admission close does not stop the reader.
ReadReply(g) == /\ child[g].reader = "read" /\ child[g].pending
                /\ child[g].call \in {"sent", "waiting", "timeout", "failedSent"}
                /\ child' = [child EXCEPT ![g].reader = "reply"]
                /\ UNCHANGED <<profile, wanted, killed, disconnect, slot, seen, clearing, lock, lookup, faults>>

RemoveReply(g) == /\ child[g].reader = "reply" /\ child[g].delivery # "replyClaim"
                  /\ child' = [child EXCEPT ![g].pending = FALSE,
                                             ![g].delivery = IF child[g].pending THEN "replyClaim" ELSE @,
                                             ![g].reader = IF child[g].pending THEN @ ELSE "read"]
                  /\ faults' = IF CloseClaimRace(g) THEN faults \union {"replyWonClose"} ELSE faults
                  /\ UNCHANGED <<profile, wanted, killed, disconnect, slot, seen, clearing, lock, lookup>>

OfferReply(g) == /\ child[g].delivery = "replyClaim"
                 /\ child' = [child EXCEPT ![g].delivery = "replyOffer", ![g].reader = "read"]
                 /\ UNCHANGED <<profile, wanted, killed, disconnect, slot, seen, clearing, lock, lookup, faults>>

\* client.clj:594-614,738-763. The inbox outcome and finally removal are distinct.
Poll(g) == /\ child[g].call = "waiting"
           /\ child' = [child EXCEPT ![g].call = CASE child[g].delivery = "replyOffer" -> "reply"
                                             [] child[g].delivery = "eofOffer" -> "streamError"
                                             [] OTHER -> "timeout"]
           /\ UNCHANGED <<profile, wanted, killed, disconnect, slot, seen, clearing, lock, lookup, faults>>

Cleanup(g) == /\ child[g].call \in Terminal /\ child[g].pending
              /\ child' = [child EXCEPT ![g].pending = FALSE]
              /\ UNCHANGED <<profile, wanted, killed, disconnect, slot, seen, clearing, lock, lookup, faults>>

Step == \/ \E rev \in Revisions \union {Null} : Edit(rev)
        \/ Kill \/ Clear \/ SnapshotClearKeys \/ FinishSplitClear
        \/ ReadSpec \/ ReadSlot \/ CheckExisting \/ ReturnExisting \/ ResumeLookup
        \/ ObserveInvalid \/ \E source \in {"health", "ensure", "operator"} : Drop(source)
        \/ \E g \in Generations :
             \/ Begin(g) \/ Handshake(g) \/ FailHandshake(g) \/ CheckAccept(g) \/ CheckWinner(g)
             \/ Publish(g) \/ ReturnConnected(g) \/ ChooseLegacy(g)
             \/ \E h \in Generations : RetryLegacy(g, h)
             \/ BeginClose(g) \/ CloseStdin(g) \/ FinishClose(g) \/ Exit(g) \/ MarkEOF(g) \/ Drain(g)
             \/ CheckOpen(g) \/ Register(g) \/ Emit(g) \/ Flush(g) \/ WriteError(g)
             \/ ReadReply(g) \/ RemoveReply(g) \/ OfferReply(g) \/ Poll(g) \/ Cleanup(g)

Done == /\ ~ENABLED Step /\ UNCHANGED vars
Next == Step \/ Done
Spec == /\ Init /\ [][Next]_vars
        /\ \A g \in Generations : (DrainFair => WF_vars(Drain(g))) /\ (PollFair => WF_vars(Poll(g)))

TypeOK == /\ profile \in {"life", "edit", "stop", "wire", "handoff"}
          /\ wanted \in Revisions \union {Null} /\ killed \in BOOLEAN /\ disconnect \in BOOLEAN
          /\ slot \in Handle /\ seen \in Handle /\ clearing \in ClearPhases /\ faults \subseteq Faults
          /\ lock \in [owner : Handle, permit : BOOLEAN, winner : {"notChecked", "absent", "live", "dead", "different"}]
          /\ lookup \in [phase : {"idle", "spec", "spawn", "entry", "reuse", "evict", "afterClose"},
                         rev : Revisions \union {Null}, handle : Handle]
          /\ child \in [Generations -> [rev : Revisions \union {Null}, stage : Stages,
                                       stream : Streams, running : BOOLEAN, ret : Handle, waitClose : Handle,
                                       call : Calls, pending : BOOLEAN, delivery : Delivery, reader : Readers]]

PoolOwnsSettled == \A g \in Generations : (g = slot) <=> (child[g].stage = "settled")
CheckedPublication == "refusedPublish" \notin faults
CheckedWinner == "uncheckedWinner" \notin faults
CheckRefusesClosed == "closedAdmission" \notin faults
OneDeliveryOwner == \A g \in Generations : child[g].pending => child[g].delivery = "none"
OutcomeFromInbox == \A g \in Generations :
    /\ child[g].call = "reply" => child[g].delivery = "replyOffer"
    /\ child[g].call = "streamError" => child[g].delivery = "eofOffer"
EOFDone == \A g \in Generations : (child[g].stream = "eof") ~> (child[g].stream = "drained")
WaitDone == \A g \in Generations : (child[g].call = "waiting") ~> (child[g].call # "waiting")

NoStaleDrop == "staleReconcile" \notin faults
NoStaleEnsure == "staleEnsure" \notin faults
\* Stronger properties considered in the other projections; see the code map.
NoWrongAdoption == "wrongAdopt" \notin faults
LiveAtAdoption == "deadAdopt" \notin faults
LiveAtReturn == "deadReturn" \notin faults
LiveAtExistingReturn == "deadExistingReturn" \notin faults
DrainBeforeExplicitStop == "stopBeforeDrain" \notin faults
\* Reachability probes: each invariant excludes one order of the same competing removes.
NoReplyWinsCloseRace == "replyWonClose" \notin faults
NoDrainWinsCloseRace == "drainWonClose" \notin faults
CorrectSpecAtReturn == "wrongReturn" \notin faults
OnlyLivePublish == "deadPublish" \notin faults
NoPublishAfterConfigChange == "lateConfigPublish" \notin faults
NoLateWait == \A g \in Generations :
    ~(child[g].stream = "drained" /\ child[g].call = "waiting" /\ child[g].pending)
NoLateTimeout == \A g \in Generations :
    ~(child[g].stream = "drained" /\ child[g].call = "timeout" /\ child[g].pending)
NoConnectionAfterClear == HasClear /\ wanted = Null /\ clearing = NoClear => slot = Null
====
