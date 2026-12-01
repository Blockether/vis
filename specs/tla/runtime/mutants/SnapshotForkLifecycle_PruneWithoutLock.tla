---- MODULE SnapshotForkLifecycle_PruneWithoutLock ----
EXTENDS Naturals

\* SandboxPersistence owns the bytes and guest calls. This model sees spill and
\* defs as separate file changes (python/env.clj:2495-2557).
\* SessionTurnRuntime owns turn admission and bounded close (loop.clj:424-477).
\* CouncilChildTurn owns child admission and handoff (gateway/state.clj:9198-9266).
CONSTANTS SessionCount, LastTurn, Keep, Stress, Faults
VARIABLES rows, disk, save, fork, restore, badFork, badPrune, forkImage, forkLost, proposal
vars == <<rows, disk, save, fork, restore, badFork, badPrune, forkImage, forkLost>>

SessionId == 1..SessionCount
Source == 1
Live == 0
Turns == 1..LastTurn
Slots == 0..LastTurn
SaveTurn == LastTurn - 1
Versions == 0..3
Pair(d, s) == [defs |-> d, spill |-> s]
EmptyPair == Pair(0, 0)
EmptyDisk == [k \in Slots |-> EmptyPair]
Consistent(p) == p.defs = 0 \/ p.spill = 0 \/ p.defs = p.spill
Row(status, cut) == [status |-> status, cut |-> cut]
IdleFork == [phase |-> "idle", src |-> Source, dst |-> 2, pins |-> {}, pick |-> Live, mapped |-> 0, whole |-> FALSE]
IdleRestore == [phase |-> "new", sid |-> Source, defs |-> 0, spill |-> 0]

Init ==
  /\ proposal = 0
  /\ rows = [s \in SessionId |-> IF s = Source THEN Row("active", LastTurn)
                                 ELSE Row("absent", 0)]
  /\ \E legacy \in BOOLEAN :
       disk = [s \in SessionId |-> [k \in Slots |->
         IF s # Source THEN EmptyPair
         ELSE IF k = Live THEN Pair(2, 2)
         ELSE IF legacy THEN EmptyPair
         ELSE IF k = SaveTurn THEN Pair(2, 2)
         ELSE IF k = 1 THEN Pair(1, 1)
         ELSE EmptyPair]]
  /\ save = "new"
  /\ fork = IdleFork
  /\ restore = IdleRestore
  /\ badFork = FALSE
  /\ badPrune = FALSE
  /\ forkImage = [s \in SessionId |-> EmptyDisk]
  /\ forkLost = [s \in SessionId |-> FALSE]

Active(s) == rows[s].status = "active"
Disposed(s) == rows[s].status \in {"disposed", "cleaned"}
Writing == save \in {"spill", "defs", "checkpoint", "checkpointDefs"}
Copying == fork.phase \in {"spill", "defs"}
ForkLock(s) == Copying /\ s \in {fork.src, fork.dst}
Free(s) == ~ForkLock(s) /\ ~(s = Source /\ Writing)
Reading(s) == restore.phase = "spill" /\ restore.sid = s
Best(ks) == CHOOSE k \in ks : \A j \in ks : j <= k

\* The first disposed check is BEFORE the lock (python/env.clj:2697-2700).
SaveAdmit ==
  /\ save = "new"
  /\ ~Disposed(Source)
  /\ (Stress \/ ~Reading(Source))
  /\ save' = "admitted"
  /\ UNCHANGED <<rows, disk, fork, restore, badFork, badPrune, forkImage, forkLost>>

\* Nested persist checks disposed AFTER the outer checkpoint takes the lock (:2510-2513,2699-2703).
SaveLock ==
  /\ save = "admitted"
  /\ Free(Source)
  /\ (Stress \/ ~Reading(Source))
  /\ save' = IF ~Disposed(Source) THEN "spill" ELSE "done"
  /\ UNCHANGED <<rows, disk, fork, restore, badFork, badPrune, forkImage, forkLost>>

\* Publish spill before defs (python/env.clj:2400-2430,2551-2556).
SaveSpill ==
  /\ save = "spill"
  /\ disk' = [disk EXCEPT ![Source][Live].spill = 3]
  /\ save' = "defs"
  /\ UNCHANGED <<rows, fork, restore, badFork, badPrune, forkImage, forkLost>>

SaveDefs ==
  /\ save = "defs"
  /\ disk' = [disk EXCEPT ![Source][Live].defs = 3]
  /\ save' = "checkpoint"
  /\ UNCHANGED <<rows, fork, restore, badFork, badPrune, forkImage, forkLost>>

\* A failed defs replace keeps the old defs. Persist catches it (paths.clj:330-339,
\* python/env.clj:2551-2557). The outer checkpoint still mirrors the disk.
SaveDefsFail ==
  /\ Faults
  /\ save = "defs"
  /\ save' = "checkpoint"
  /\ UNCHANGED <<rows, disk, fork, restore, badFork, badPrune, forkImage, forkLost>>

\* The outer checkpoint checks disposal again before mirror (python/env.clj:2701-2714).
CheckpointSpill ==
  /\ save = "checkpoint"
  /\ ~Disposed(Source)
  /\ disk' = [disk EXCEPT ![Source][SaveTurn].spill = disk[Source][Live].spill]
  /\ save' = "checkpointDefs"
  /\ UNCHANGED <<rows, fork, restore, badFork, badPrune, forkImage, forkLost>>

CheckpointDefs ==
  /\ save = "checkpointDefs"
  /\ disk' = [disk EXCEPT ![Source][SaveTurn].defs = disk[Source][Live].defs]
  /\ save' = "done"
  /\ UNCHANGED <<rows, fork, restore, badFork, badPrune, forkImage, forkLost>>

CheckpointSkip ==
  /\ save = "checkpoint"
  /\ Disposed(Source)
  /\ save' = "done"
  /\ UNCHANGED <<rows, disk, fork, restore, badFork, badPrune, forkImage, forkLost>>

\* Fork commits its DB row before copy (gateway/state.clj:9489-9510).
ForkRow(s, d, k) ==
  /\ fork.phase \in {"idle", "stopped"}
  /\ Active(s) /\ s < d /\ rows[d].status = "absent"
  /\ k <= rows[s].cut
  /\ rows' = [rows EXCEPT ![d] = Row("active", k)]
  /\ fork' = [IdleFork EXCEPT !.phase = "row", !.src = s, !.dst = d, !.whole = (k = rows[s].cut)]
  /\ UNCHANGED <<disk, save, restore, badFork, badPrune, forkImage, forkLost>>

\* Council child creates no saved defs or fork turns (gateway/state.clj:9227-9266,
\* persistance/sqlite/core.clj:6937-6941). It can get a model-input checkpoint, not a file.
ChildRow(s, d) ==
  /\ Stress
  /\ Active(s) /\ s < d /\ rows[d].status = "absent"
  /\ rows' = [rows EXCEPT ![d] = Row("active", 0)]
  /\ UNCHANGED <<disk, save, fork, restore, badFork, badPrune, forkImage, forkLost>>

\* Read destination turns and capture the ID map BEFORE calling the file-copy function.
\* The through-turn and whole flag are from the earlier source list (gateway/state.clj:9502-9509).
ForkMap ==
  /\ fork.phase = "row"
  /\ fork' = [fork EXCEPT !.phase = "pending",
                         !.mapped = IF Active(fork.dst) THEN rows[fork.dst].cut ELSE 0]
  /\ UNCHANGED <<rows, disk, save, restore, badFork, badPrune, forkImage, forkLost>>

\* Acquire both file locks in id order and select checkpoints (python/env.clj:2812-2834).
\* Source and destination row status is not checked here. An empty checkpoint has
\* a marker on disk; the bounded fixture uses nonempty checkpoint files only.
ForkSelect ==
  /\ fork.phase = "pending"
  /\ Free(fork.src)
  /\ Free(fork.dst)
  /\ LET src == disk[fork.src]
         existing == {k \in Turns : src[k].defs # 0}
         pins == {k \in existing : k <= fork.mapped}
         canUseLive == fork.whole /\ existing = {}
     IN \/ /\ pins = {} /\ ~canUseLive
           /\ fork' = IdleFork
        \/ /\ pins # {} \/ canUseLive
           /\ fork' = [fork EXCEPT !.phase = "spill", !.pins = pins,
                                  !.pick = IF pins = {} THEN Live ELSE Best(pins)]
  /\ UNCHANGED <<rows, disk, save, restore, badFork, badPrune, forkImage, forkLost>>

\* Copy the turn checkpoints first, then the live spill. The turn copies are
\* grouped: only a fork, prune or delete can see those turn paths in this model.
\* The spill index goes before the defs file (python/env.clj:2642-2663,2821-2834).
ForkCopySpill ==
  /\ fork.phase = "spill"
  /\ LET s == fork.src
         d == fork.dst
     IN disk' = [disk EXCEPT ![d] = [k \in Slots |->
          IF k \in fork.pins THEN disk[s][k]
          ELSE IF k = Live THEN Pair(disk[d][Live].defs, disk[s][fork.pick].spill)
          ELSE disk[d][k]]]
  /\ fork' = [fork EXCEPT !.phase = "defs"]
  /\ UNCHANGED <<rows, save, restore, badFork, badPrune, forkImage, forkLost>>

\* Hard links (or copies) share immutable bytes, not a mutable path;
\* subsequent writes replace the name (python/env.clj:2585-2622, paths.clj:350-366).
ForkCopyDefs ==
  /\ fork.phase = "defs"
  /\ LET d == fork.dst
         copied == Pair(disk[fork.src][fork.pick].defs, disk[d][Live].spill)
     IN /\ disk' = [disk EXCEPT ![d][Live] = copied]
        /\ badFork' = (badFork \/ ~Consistent(copied) \/
                        (\E k \in fork.pins : ~Consistent(disk[d][k])))
        /\ forkImage' = [forkImage EXCEPT ![d] = [disk[d] EXCEPT ![Live] = copied]]
  /\ fork' = IdleFork
  /\ UNCHANGED <<rows, save, restore, badPrune, forkLost>>

\* Read the turn list and prune under the file lock; keep the window plus the last
\* checkpoint before it. Zero retention removes turn states only (python/env.clj:2745-2782,
\* gateway/state.clj:10816-10856,11035-11048, loop/python_exec.clj:942-954).
Prune(s, keep) ==
  /\ Active(s)
  /\ LET cut == rows[s].cut
         split == IF cut > keep THEN cut - keep ELSE 0
         older == {k \in Turns : k <= split /\ disk[s][k].defs # 0}
         window == {k \in Turns : split < k /\ k <= cut}
         kept == IF window = {} \/ older = {} THEN window ELSE window \cup {Best(older)}
         gone == {k \in Turns : k \notin kept /\ disk[s][k] # EmptyPair}
     IN /\ gone # {}
        /\ disk' = [disk EXCEPT ![s] = [k \in Slots |->
             IF k \in gone THEN EmptyPair ELSE disk[s][k]]]
        /\ badPrune' = (badPrune \/
             (Copying /\ s = fork.src /\ (gone \cap fork.pins) # {}))
  /\ UNCHANGED <<rows, save, fork, restore, badFork, forkImage, forkLost>>

\* DB delete and background teardown are separate (gateway/state.clj:10940-10970,10984-11003).
DeleteRow(s) ==
  /\ Active(s)
  /\ rows' = [rows EXCEPT ![s].status = "deleted"]
  /\ UNCHANGED <<disk, save, fork, restore, badFork, badPrune, forkImage, forkLost>>

\* Close can force-dispose after waiting for the turn lock (loop.clj:458-477).
Dispose(s) ==
  /\ rows[s].status = "deleted"
  /\ (Stress \/ ~Reading(s))
  /\ rows' = [rows EXCEPT ![s].status = "disposed"]
  /\ UNCHANGED <<disk, save, fork, restore, badFork, badPrune, forkImage, forkLost>>

\* Delete takes the file lock and unlinks live and turn files (python/env.clj:2565-2582).
Clean(s) ==
  /\ rows[s].status = "disposed"
  /\ Free(s)
  /\ rows' = [rows EXCEPT ![s].status = "cleaned"]
  /\ disk' = [disk EXCEPT ![s] = EmptyDisk]
  /\ forkLost' = [forkLost EXCEPT ![s] = TRUE]
  /\ UNCHANGED <<save, fork, restore, badFork, badPrune, forkImage>>

\* The cold sandbox reads live defs first, then the spill index and values; it does
\* not take the defs lock (loop/environment.clj:842-848, python/env.clj:2842-2925).
\* In the small profile an ordinary local restore is serialized with the source
\* turn. Stress allows a reader in another process using the same snapshot paths.
RestoreDefs(s) ==
  /\ restore.phase = "new"
  /\ Active(s)
  /\ (Stress \/ (s # Source \/ save \in {"new", "done"}))
  /\ disk[s][Live].defs # 0
  /\ restore' = [phase |-> "spill", sid |-> s, defs |-> disk[s][Live].defs, spill |-> 0]
  /\ UNCHANGED <<rows, disk, save, fork, badFork, badPrune, forkImage, forkLost>>

RestoreSpill ==
  /\ restore.phase = "spill"
  /\ restore' = [restore EXCEPT !.phase = "done", !.spill = disk[restore.sid][Live].spill]
  /\ UNCHANGED <<rows, disk, save, fork, badFork, badPrune, forkImage, forkLost>>

\* Fault/observation profiles: a cold open can see an ordinary fork row before
\* the files are ready, and file-copy errors are caught before registry publication.
\* gateway/state.clj:9489-9511; python/env.clj:2835-2839,2903-2925.
EarlyOpen ==
  /\ Faults /\ fork.phase \in {"row", "pending", "spill", "defs", "failed", "stopped"}
  /\ Active(fork.dst) /\ restore.phase = "new"
  /\ disk[fork.dst][Live].defs = 0
  /\ restore' = [IdleRestore EXCEPT !.phase = "openedEmptyFork", !.sid = fork.dst]
  /\ UNCHANGED <<rows, disk, save, fork, badFork, badPrune, forkImage, forkLost>>

ForkCopyFail ==
  /\ Faults /\ Copying
  /\ fork' = [fork EXCEPT !.phase = "failed"]
  /\ UNCHANGED <<rows, disk, save, restore, badFork, badPrune, forkImage, forkLost>>

PublishFailedFork ==
  /\ fork.phase = "failed" /\ Active(fork.dst)
  /\ fork' = [fork EXCEPT !.phase = "publishedFailure"]
  /\ UNCHANGED <<rows, disk, save, restore, badFork, badPrune, forkImage, forkLost>>

\* A gateway death loses the in-memory request, not the committed destination
\* row or files. Another request can allocate a new ID, not resume this copy.
StopDuringFork ==
  /\ Faults /\ fork.phase \in {"row", "pending", "spill", "defs"}
  /\ fork' = [fork EXCEPT !.phase = "stopped"]
  /\ UNCHANGED <<rows, disk, save, restore, badFork, badPrune, forkImage, forkLost>>

\* Gateway stop after the checkpoint index is visible; a later gateway selects it
\* by the old source file (python/env.clj:2642-2664,2698-2714,2817-2834).
StopDuringCheckpoint ==
  /\ Faults /\ save = "checkpointDefs"
  /\ save' = "done"
  /\ UNCHANGED <<rows, disk, fork, restore, badFork, badPrune, forkImage, forkLost>>

LegacyNext ==
  \/ SaveAdmit \/ SaveLock \/ SaveSpill \/ SaveDefs \/ SaveDefsFail
  \/ CheckpointSpill \/ CheckpointDefs \/ CheckpointSkip
  \/ ForkMap \/ ForkSelect \/ ForkCopySpill \/ ForkCopyDefs \/ RestoreSpill
  \/ EarlyOpen \/ ForkCopyFail \/ PublishFailedFork \/ StopDuringFork \/ StopDuringCheckpoint
  \/ \E s \in SessionId :
       \/ DeleteRow(s) \/ Dispose(s) \/ Clean(s) \/ RestoreDefs(s)
       \/ \E keep \in {0, Keep} : Prune(s, keep)
       \/ \E d \in SessionId : ChildRow(s, d) \/ (\E k \in Turns : ForkRow(s, d, k))
  \/ UNCHANGED vars

Next == LegacyNext /\ UNCHANGED proposal

TypeOK ==
  /\ rows \in [SessionId -> [status : {"absent", "active", "deleted", "disposed", "cleaned"},
                            cut : Slots]]
  /\ disk \in [SessionId -> [Slots -> [defs : Versions, spill : Versions]]]
  /\ save \in {"new", "admitted", "spill", "defs", "checkpoint", "checkpointDefs", "done"}
  /\ fork \in [phase : {"idle", "row", "pending", "spill", "defs", "failed", "publishedFailure", "stopped"},
              src : SessionId, dst : SessionId, pins : SUBSET Turns, pick : Slots,
              mapped : Slots, whole : BOOLEAN]
  /\ restore \in [phase : {"new", "spill", "done", "openedEmptyFork"}, sid : SessionId, defs : Versions, spill : Versions]
  /\ badFork \in BOOLEAN /\ badPrune \in BOOLEAN
  /\ forkImage \in [SessionId -> [Slots -> [defs : Versions, spill : Versions]]]
  /\ forkLost \in [SessionId -> BOOLEAN]

ForkOneSavePoint == ~badFork
ForkComplete == \A s \in SessionId :
  \A k \in Slots : (forkImage[s][k].defs = 0) = (forkImage[s][k].spill = 0)
DeleteWins == \A s \in SessionId : rows[s].status = "cleaned" => disk[s] = EmptyDisk
DeleteWinsSource == rows[Source].status = "cleaned" => disk[Source] = EmptyDisk
PruneKeepsInUse == ~badPrune
ForkRemainsIndependent == \A s \in SessionId :
  (forkImage[s] # EmptyDisk /\ ~forkLost[s]) =>
    /\ disk[s][Live] = forkImage[s][Live]
    /\ \A k \in Turns : disk[s][k] \in {EmptyPair, forkImage[s][k]}
RestoreOneSavePoint ==
  (restore.phase = "done" /\ restore.spill # 0) => restore.defs = restore.spill
RestoreKeepsSpill == restore.phase = "done" => restore.spill # 0
DestinationOpenReady == restore.phase # "openedEmptyFork"
DestinationPublishReady == fork.phase # "publishedFailure"

\* PROPOSAL: host catalog protocol, not today's gateway implementation.
\* SandboxPersistence supplies verified immutable SnapshotManifest objects from
\* its adapter and EffectOwner checks. This model checks publication, pins and reclamation.
SnapshotRevision == 1..2
NoRevision == 0
ProposalSessions == 1..2
Destination == 2
TurnSlot == 1
\* One compatible RuntimeId / FormatId / FormatVersion in this profile.
\* Values are artifact revision labels, not actual bytes or path names.
SnapshotManifest(r) ==
  [RuntimeId |-> "selected", FormatId |-> "native", FormatVersion |-> 1,
   SnapshotRevision |-> r, source |-> r,
   value |-> IF r = 1 THEN 1 ELSE proposal.stagedValue,
   inventory |-> {"helper", "blob"}]
ProposalReadIdle == [phase |-> "idle", session |-> Source, revision |-> NoRevision, epoch |-> 0]

ProposalInit ==
  /\ rows = 0 /\ disk = 0 /\ save = 0 /\ fork = 0 /\ restore = 0
  /\ badFork = 0 /\ badPrune = 0 /\ forkImage = 0 /\ forkLost = 0
  /\ proposal = [online |-> TRUE, stoppedOnce |-> FALSE,
                  status |-> <<"ready", "absent">>, deleteEpoch |-> <<0, 0>>,
                  live |-> <<1, NoRevision>>, turn |-> <<1, NoRevision>>, lastLive |-> 1,
                  manifests |-> {1},
                  savePhase |-> "idle", saveEpoch |-> 0, expectedLive |-> NoRevision,
                  stagedValue |-> NoRevision,
                  forkPhase |-> "idle", forkEpoch |-> 0, forkPin |-> NoRevision,
                  forkImage |-> NoRevision, restore |-> ProposalReadIdle]

SessionEpoch(s) == proposal.deleteEpoch[s]
SnapshotRef(s, slot) == IF slot = Live THEN proposal.live[s] ELSE proposal.turn[s]
SnapshotPin == {proposal.forkPin, proposal.restore.revision} \ {NoRevision}
Selected == {SnapshotRef(s, slot) : s \in ProposalSessions, slot \in {Live, TurnSlot}}

\* Adapter capture and check of contents occur in SandboxPersistence. No live
\* reference can point to stage 2 until the host publishes it as verified.
PStageSave(r) ==
  /\ proposal.online /\ proposal.status[Source] = "ready"
  /\ proposal.savePhase = "idle"
  /\ proposal' = [proposal EXCEPT !.savePhase = "staged",
                                    !.saveEpoch = SessionEpoch(Source),
                                    !.expectedLive = proposal.lastLive, !.stagedValue = r]

PVerifySave ==
  /\ proposal.online /\ proposal.savePhase = "staged"
  /\ SnapshotManifest(2).source = SnapshotManifest(2).value
  /\ proposal' = [proposal EXCEPT !.savePhase = "verified", !.manifests = @ \cup {2}]

\* The admitted EffectOwner (SessionId, TurnRunKey, InvocationId, WorkerGeneration)
\* is fixed. Test stale owners in SandboxPersistence, not in this profile.
\* Publish both refs in this transaction; a real reference can also commit alone.
PCommitSave ==
  /\ proposal.online /\ proposal.savePhase = "verified"
  /\ SessionEpoch(Source) = proposal.saveEpoch
  /\ proposal.lastLive = proposal.expectedLive
  /\ proposal' = [proposal EXCEPT !.savePhase = "settled",
                                    !.live[Source] = 2, !.turn[Source] = 2, !.lastLive = 2]

PAbortSave ==
  /\ proposal.savePhase \in {"staged", "verified"}
  /\ proposal' = [proposal EXCEPT !.savePhase = "settled"]

\* Admission, exact retained turn selection, and durable pin form one transaction.
\* A no-block turn may have a resolved ref to an earlier revision; no ref means
\* unavailable. Never substitute the live ref or a different retained revision.
PAdmitFork ==
  /\ proposal.online /\ proposal.status[Source] = "ready"
  /\ proposal.status[Destination] = "absent" /\ proposal.forkPhase = "idle"
  /\ LET wanted == SnapshotRef(Source, TurnSlot)
        IN IF wanted = NoRevision
           THEN proposal' = [proposal EXCEPT !.forkPhase = "unavailable"]
           ELSE proposal' = [proposal EXCEPT !.status[Destination] = "pending",
                    !.forkPhase = "admitted", !.forkPin = wanted, !.forkImage = wanted,
                    !.forkEpoch = SessionEpoch(Destination)]

\* Stage is not authorization. Retry uses the durable original pin, not a fresh
\* lookup. A failure leaves the destination hidden. Delete rejects publication.
PStageFork ==
  /\ proposal.online /\ proposal.forkPhase = "admitted"
  /\ proposal.forkPin \in proposal.manifests
  /\ proposal' = [proposal EXCEPT !.forkPhase = "staged"]

PForkWriteFail ==
  /\ proposal.online /\ proposal.forkPhase = "staged"
  /\ proposal' = [proposal EXCEPT !.forkPhase = "admitted"]

PCommitFork ==
  /\ proposal.online /\ proposal.forkPhase = "staged"
  /\ SessionEpoch(Destination) = proposal.forkEpoch
  /\ proposal.forkPin \in proposal.manifests
  /\ proposal' = [proposal EXCEPT !.forkPhase = "ready", !.status[Destination] = "ready",
      !.live[Destination] = proposal.forkPin, !.turn[Destination] = proposal.forkPin,
      !.forkPin = NoRevision]

PAbortFork ==
  /\ proposal.forkPhase \in {"admitted", "staged"}
  /\ proposal' = [proposal EXCEPT !.forkPhase = "aborted", !.forkPin = NoRevision,
              !.status[Destination] = IF @ = "deleted" THEN @ ELSE "refused"]

PDelete(s) ==
  /\ proposal.status[s] \in {"ready", "pending"}
  /\ proposal' = [proposal EXCEPT !.status[s] = "deleted", !.deleteEpoch[s] = @ + 1,
                                    !.live[s] = NoRevision, !.turn[s] = NoRevision]

PPrune(s) ==
  /\ proposal.status[s] = "ready" /\ SnapshotRef(s, TurnSlot) # NoRevision
  /\ proposal' = [proposal EXCEPT !.turn[s] = NoRevision]

\* Catalog deletion and artifact reclamation have different linearization points.
\* The collector sees both fork and open pins, even if an owning gateway stopped.
PGC(r) ==
  /\ r \in proposal.manifests /\ r \notin Selected
  /\ r \notin SnapshotPin
  /\ ~(r = 2 /\ proposal.savePhase = "verified")
  /\ proposal' = [proposal EXCEPT !.manifests = @ \ {r}]

\* Cold open is admitted only after the destination is Ready. Keep the durable
\* pin until read completion, cancellation or confirmed death, not a local wait.
POpen(s) ==
  /\ proposal.online /\ proposal.restore.phase = "idle"
  /\ proposal.status[s] \in {"ready", "pending"}
  /\ proposal.status[s] = "ready"
  /\ proposal' = [proposal EXCEPT !.restore =
       [phase |-> IF SnapshotRef(s, Live) = NoRevision THEN "openedUnready" ELSE "reading",
        session |-> s, revision |-> SnapshotRef(s, Live), epoch |-> SessionEpoch(s)]]

PFinishRead ==
  /\ proposal.online /\ proposal.restore.phase = "reading"
  /\ LET r == proposal.restore.revision
        s == proposal.restore.session
        m == SnapshotManifest(r)
     IN proposal' = [proposal EXCEPT !.restore.revision = NoRevision,
          !.restore.phase = IF proposal.restore.epoch # SessionEpoch(s) THEN "deleted"
            ELSE IF r \in proposal.manifests /\ m.source = m.value
                 THEN "restored" ELSE "unavailable"]

\* One acknowledged gateway death. The catalog and verified artifacts survive.
\* A different actor can still delete, prune and collect while it is down.
PStop ==
  /\ proposal.online /\ ~proposal.stoppedOnce
  /\ proposal' = [proposal EXCEPT !.online = FALSE, !.stoppedOnce = TRUE,
     !.savePhase = IF @ \in {"staged", "verified"} THEN "settled" ELSE @,
     !.forkPhase = IF @ = "staged" THEN "admitted" ELSE @]

PRecover ==
  /\ ~proposal.online
  /\ proposal' = [proposal EXCEPT !.online = TRUE,
       !.restore = IF @.phase = "reading" THEN ProposalReadIdle ELSE @]

ProposalStep ==
  \/ \E r \in SnapshotRevision : PStageSave(r)
  \/ PVerifySave \/ PCommitSave \/ PAbortSave
  \/ PAdmitFork \/ PStageFork \/ PForkWriteFail \/ PCommitFork \/ PAbortFork
  \/ PStop \/ PRecover \/ PFinishRead
  \/ \E s \in ProposalSessions : PDelete(s) \/ PPrune(s) \/ POpen(s)
  \/ \E r \in SnapshotRevision : PGC(r)
  \/ UNCHANGED proposal

ProposalNext == ProposalStep /\ UNCHANGED vars

ProposalTypeOK == proposal \in [online : BOOLEAN, stoppedOnce : BOOLEAN,
  status : [ProposalSessions -> {"ready", "absent", "pending", "refused", "deleted"}],
  deleteEpoch : [ProposalSessions -> 0..1],
  live : [ProposalSessions -> 0..2], turn : [ProposalSessions -> 0..2], lastLive : SnapshotRevision,
  manifests : SUBSET SnapshotRevision,
  savePhase : {"idle", "staged", "verified", "settled"}, saveEpoch : 0..1, expectedLive : 0..2, stagedValue : 0..2,
  forkPhase : {"idle", "unavailable", "admitted", "staged", "ready", "aborted"},
  forkEpoch : 0..1, forkPin : 0..2, forkImage : 0..2,
  restore : [phase : {"idle", "reading", "openedUnready", "restored", "deleted", "unavailable"},
             session : ProposalSessions, revision : 0..2, epoch : 0..1]]

ProposalCommittedComplete == \A r \in proposal.manifests :
  SnapshotManifest(r).source = SnapshotManifest(r).value
ProposalPinsProtected == SnapshotPin \subseteq proposal.manifests
ProposalRefsProtected == (Selected \ {NoRevision}) \subseteq proposal.manifests
ProposalDeleteWins(s) == SessionEpoch(s) # 0 =>
  /\ proposal.status[s] = "deleted"
  /\ SnapshotRef(s, Live) = NoRevision /\ SnapshotRef(s, TurnSlot) = NoRevision
ProposalSaveDeleteWins == ProposalDeleteWins(Source)
ProposalForkDeleteWins == ProposalDeleteWins(Destination)
ProposalReadyBeforeOpen == proposal.restore.phase # "openedUnready"
ProposalForkIndependence == proposal.status[Destination] = "ready" =>
  /\ proposal.forkImage \in SnapshotRevision
  /\ SnapshotRef(Destination, Live) = proposal.forkImage
  /\ SnapshotRef(Destination, TurnSlot) \in {NoRevision, proposal.forkImage}
====
