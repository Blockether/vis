---- MODULE SnapshotForkLifecycle ----
EXTENDS Naturals

\* SandboxPersistence owns the bytes and guest calls. Catalog publication
\* selects one complete revision (session/checkpoint.clj:234-244).
\* SessionTurnRuntime owns turn admission and bounded close (loop.clj:428-481).
\* CouncilChildTurn owns child admission and handoff (gateway/state.clj:9348-9419).
CONSTANTS SessionCount, LastTurn, Keep, Stress, Faults
VARIABLES rows, disk, save, fork, restore, badFork, badPrune, forkImage, forkLost, proposal
vars == <<rows, disk, save, fork, restore, badFork, badPrune, forkImage, forkLost>>

SessionId == 1..SessionCount
Source == 1
Live == 0
Turns == 1..LastTurn
Slots == 0..LastTurn
\* One retained catalog ID may have no row in the DB turn list.
CatalogTurnIds == Turns \cup {LastTurn + 1}
SaveTurn == LastTurn - 1
Versions == 0..3
Pair(d, s) == [defs |-> d, spill |-> s]
EmptyPair == Pair(0, 0)
EmptyDisk == [k \in Slots |-> EmptyPair]
Consistent(p) == p.defs = 0 \/ p.spill = 0 \/ p.defs = p.spill
Row(status, cut) == [status |-> status, cut |-> cut, pruned |-> {}]
IdleFork == [phase |-> "idle", src |-> Source, dst |-> 2, pins |-> {}, pick |-> Live, mapped |-> 0, whole |-> FALSE, staged |-> EmptyDisk, deletedAtAdmission |-> FALSE, gapAtAdmission |-> FALSE, staleFallback |-> FALSE]
IdleRestore == [phase |-> "new", sid |-> Source, defs |-> 0, spill |-> 0]

Init ==
  /\ proposal = 0
  /\ \E legacy, offListHistory \in BOOLEAN :
       /\ (offListHistory => Stress /\ legacy)
       /\ rows = [s \in SessionId |->
             IF s # Source THEN Row("absent", 0)
             ELSE [Row("active", LastTurn) EXCEPT
                    !.pruned = IF offListHistory THEN {LastTurn + 1} ELSE {}]]
       /\ disk = [s \in SessionId |-> [k \in Slots |->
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
Writing == save = "staged"
Copying == fork.phase \in {"spill", "defs"}
Tombstoned(s) == rows[s].status \in {"fenced", "disposed", "cleaned"}
ForkLock(s) == Copying /\ s \in {fork.src, fork.dst}
Free(s) == ~ForkLock(s) /\ ~(s = Source /\ Writing)
Best(ks) == CHOOSE k \in ks : \A j \in ks : j <= k

\* python/env.clj:2626-2635; session/checkpoint.clj:211-249. Admission
\* outside the lock can race deletion. Check the context and tombstone under the lock.
SaveAdmit ==
  /\ save = "new" /\ ~Disposed(Source)
  /\ save' = "admitted"
  /\ UNCHANGED <<rows, disk, fork, restore, badFork, badPrune, forkImage, forkLost>>

SaveLock ==
  /\ save = "admitted" /\ Free(Source)
  /\ save' = IF ~Tombstoned(Source) /\ ~Disposed(Source) THEN "staged" ELSE "done"
  /\ UNCHANGED <<rows, disk, fork, restore, badFork, badPrune, forkImage, forkLost>>

\* Publish both refs in the atomic catalog write. A failed stage or a process
\* stop before this write keeps the prior refs.
SaveCommit ==
  /\ save = "staged" /\ ~Disposed(Source)
  /\ disk' = [disk EXCEPT ![Source][Live] = Pair(3, 3), ![Source][SaveTurn] = Pair(3, 3)]
  /\ save' = "done"
  /\ UNCHANGED <<rows, fork, restore, badFork, badPrune, forkImage, forkLost>>

SaveAbort ==
  /\ save = "staged" /\ (Faults \/ Disposed(Source))
  /\ save' = "done"
  /\ UNCHANGED <<rows, disk, fork, restore, badFork, badPrune, forkImage, forkLost>>

\* gateway/state.clj:9636-9654; persistance/sqlite/core.clj:7049-7065,7135-7138.
\* Reserve a pending row in the write transaction. No reader sees it yet.
ForkRow(s, d, k, early) ==
  /\ fork.phase = "idle" /\ Active(s) /\ s < d /\ rows[d].status = "absent"
  /\ k <= rows[s].cut
  /\ rows' = [rows EXCEPT ![d] = Row(IF early THEN "active" ELSE "pending", k)]
  /\ fork' = [IdleFork EXCEPT !.phase = "pending", !.src = s, !.dst = d,
                              !.mapped = k, !.whole = (k = rows[s].cut)]
  /\ UNCHANGED <<disk, save, restore, badFork, badPrune, forkImage, forkLost>>

\* Council child creates no saved defs or fork turns (gateway/state.clj:9374-9402,
\* persistance/sqlite/core.clj:6939-6943). It can get a model-input checkpoint, not a file.
ChildRow(s, d) ==
  /\ Stress
  /\ Active(s) /\ s < d /\ rows[d].status = "absent"
  /\ rows' = [rows EXCEPT ![d] = Row("active", 0)]
  /\ UNCHANGED <<disk, save, fork, restore, badFork, badPrune, forkImage, forkLost>>

\* python/env.clj:2750-2784. Hold both locks and reject a tombstone or a gap
\* after the latest available checkpoint within the requested prefix.
ForkPins == {k \in Turns : k <= fork.mapped /\ disk[fork.src][k].defs # 0}
LastAvailable == IF ForkPins = {} THEN Live ELSE Best(ForkPins)
RequestedTurns == 1..fork.mapped
PrunedGap == \E k \in (rows[fork.src].pruned \cap RequestedTurns) : LastAvailable < k
ForkSelectIf(notDeleted, noGap, noHistory) ==
  /\ fork.phase = "pending"
  /\ Free(fork.src)
  /\ Free(fork.dst)
  /\ notDeleted /\ noGap
  /\ LET src == disk[fork.src]
         existing == {k \in Turns : src[k].defs # 0}
         pins == {k \in existing : k <= fork.mapped}
         canUseLive == fork.whole /\ existing = {} /\ noHistory
         deleted == Tombstoned(fork.src) \/ Tombstoned(fork.dst)
     IN fork' = [fork EXCEPT !.phase = IF pins = {} /\ ~canUseLive THEN "ready" ELSE "spill",
                             !.pins = pins, !.pick = IF pins = {} THEN Live ELSE Best(pins),
                             !.deletedAtAdmission = deleted, !.gapAtAdmission = PrunedGap,
                             !.staleFallback = canUseLive /\ rows[fork.src].pruned # {}]
  /\ UNCHANGED <<rows, disk, save, restore, badFork, badPrune, forkImage, forkLost>>
ForkSelect == ForkSelectIf(~Tombstoned(fork.src) /\ ~Tombstoned(fork.dst),
                           ~PrunedGap, rows[fork.src].pruned = {})

\* Stage values, then the native source, in the uncommitted destination.
\* Both locks stay held until the destination revision is whole.
ForkCopySpill ==
  /\ fork.phase = "spill"
  /\ LET src == disk[fork.src]
     IN fork' = [fork EXCEPT !.phase = "defs", !.staged = [k \in Slots |->
          IF k \in fork.pins THEN src[k]
          ELSE IF k = Live THEN Pair(0, src[fork.pick].spill)
          ELSE EmptyPair]]
  /\ UNCHANGED <<rows, disk, save, restore, badFork, badPrune, forkImage, forkLost>>

ForkCopyDefs ==
  /\ fork.phase = "defs"
  /\ LET d == fork.dst
         copied == Pair(disk[fork.src][fork.pick].defs, fork.staged[Live].spill)
         ready == [fork.staged EXCEPT ![Live] = copied]
     IN /\ disk' = [disk EXCEPT ![d] = ready]
        /\ badFork' = (badFork \/ ~Consistent(copied) \/
                        (copied.defs = 0) # (copied.spill = 0) \/
                        (\E k \in fork.pins : ~Consistent(ready[k])))
        /\ forkImage' = [forkImage EXCEPT ![d] = ready]
  /\ fork' = [fork EXCEPT !.phase = "ready"]
  /\ UNCHANGED <<rows, save, restore, badPrune, forkLost>>

\* The database commit makes a ready destination visible. The gateway can
\* register and broadcast it only after this step (gateway/state.clj:9662-9664).
ForkCommitIf(ready) ==
  /\ fork.phase # "idle" /\ ready /\ rows[fork.dst].status \in {"pending", "active"}
  /\ rows' = [rows EXCEPT ![fork.dst] = Row("active", fork.mapped)]
  /\ fork' = IF fork.phase = "ready" THEN IdleFork ELSE [fork EXCEPT !.phase = "publishedFailure"]
  /\ UNCHANGED <<disk, save, restore, badFork, badPrune, forkImage, forkLost>>
ForkCommit == ForkCommitIf(fork.phase = "ready")

\* Read the turn list after taking the file lock. SnapshotForkLifecycle_PruneWait
\* checks turn admission before and after that read. Keep the window plus the last
\* checkpoint before it. Zero retention removes turn states only (python/env.clj:2645-2686,
\* gateway/state.clj:10980-11021,11204-11217, loop/python_exec.clj:998-1007).
Prune(s, keep) ==
  /\ Active(s)
  /\ Free(s)
  /\ LET cut == rows[s].cut
         split == IF cut > keep THEN cut - keep ELSE 0
         older == {k \in Turns : k <= split /\ disk[s][k].defs # 0}
         window == {k \in Turns : split < k /\ k <= cut}
         kept == IF window = {} \/ older = {} THEN window ELSE window \cup {Best(older)}
         gone == {k \in Turns : k \notin kept /\ disk[s][k] # EmptyPair}
     IN /\ gone # {}
        /\ rows' = [rows EXCEPT ![s].pruned = @ \cup gone]
        /\ disk' = [disk EXCEPT ![s] = [k \in Slots |->
             IF k \in gone THEN EmptyPair ELSE disk[s][k]]]
        /\ badPrune' = (badPrune \/
             (Copying /\ s = fork.src /\ (gone \cap fork.pins) # {}))
  /\ UNCHANGED <<save, fork, restore, badFork, forkImage, forkLost>>

\* DB delete and the tombstone precede background teardown (gateway/state.clj:11148-11172).
DeleteRow(s) ==
  /\ Active(s)
  /\ rows' = [rows EXCEPT ![s].status = "deleted"]
  /\ UNCHANGED <<disk, save, fork, restore, badFork, badPrune, forkImage, forkLost>>

FenceDelete(s) ==
  /\ rows[s].status = "deleted" /\ Free(s)
  /\ rows' = [rows EXCEPT ![s].status = "fenced"]
  /\ UNCHANGED <<disk, save, fork, restore, badFork, badPrune, forkImage, forkLost>>

\* Close can force-dispose after waiting for the turn lock (loop.clj:462-480).
Dispose(s) ==
  /\ rows[s].status = "fenced"
  /\ rows' = [rows EXCEPT ![s].status = "disposed"]
  /\ UNCHANGED <<disk, save, fork, restore, badFork, badPrune, forkImage, forkLost>>

\* python/env.clj:2583-2593; session/checkpoint.clj:186-192. Cleanup keeps the tombstone.
Clean(s) ==
  /\ rows[s].status = "disposed"
  /\ Free(s)
  /\ rows' = [rows EXCEPT ![s].status = "cleaned"]
  /\ disk' = [disk EXCEPT ![s] = EmptyDisk]
  /\ forkLost' = [forkLost EXCEPT ![s] = TRUE]
  /\ UNCHANGED <<save, fork, restore, badFork, badPrune, forkImage>>

\* Materialize both values under the lock. Replay uses those bytes after unlock
\* (session/checkpoint.clj:287-293; python/env.clj:2885-2904).
RestoreDefs(s) ==
  /\ restore.phase = "new" /\ Active(s) /\ Free(s)
  /\ disk[s][Live].defs # 0
  /\ restore' = [phase |-> "done", sid |-> s, defs |-> disk[s][Live].defs,
                 spill |-> disk[s][Live].spill]
  /\ UNCHANGED <<rows, disk, save, fork, badFork, badPrune, forkImage, forkLost>>

EarlyOpen ==
  /\ Faults /\ fork.phase \in {"pending", "spill", "defs"}
  /\ Active(fork.dst) /\ restore.phase = "new"
  /\ disk[fork.dst][Live].defs = 0
  /\ restore' = [IdleRestore EXCEPT !.phase = "openedEmptyFork", !.sid = fork.dst]
  /\ UNCHANGED <<rows, disk, save, fork, badFork, badPrune, forkImage, forkLost>>

\* A failed callback rolls back the row. The gateway removes the staged files;
\* after process death the files can remain but no reader can select them.
ForkRollback ==
  /\ fork.phase \in {"pending", "spill", "defs", "ready"}
  /\ (Faults \/ Tombstoned(fork.src) \/ Tombstoned(fork.dst) \/
        (fork.phase = "pending" /\ Free(fork.src) /\ Free(fork.dst) /\ PrunedGap))
  /\ rows' = [rows EXCEPT ![fork.dst] = Row("cleaned", 0)]
  /\ disk' = [disk EXCEPT ![fork.dst] = EmptyDisk]
  /\ forkImage' = [forkImage EXCEPT ![fork.dst] = EmptyDisk]
  /\ fork' = IdleFork
  /\ UNCHANGED <<save, restore, badFork, badPrune, forkLost>>

BaselineNext ==
  \/ SaveAdmit \/ SaveLock \/ SaveCommit \/ SaveAbort
  \/ ForkSelect \/ ForkCopySpill \/ ForkCopyDefs \/ ForkCommit \/ ForkRollback \/ EarlyOpen
  \/ \E s \in SessionId :
       \/ DeleteRow(s) \/ FenceDelete(s) \/ Dispose(s) \/ Clean(s) \/ RestoreDefs(s)
       \/ \E keep \in {0, Keep} : Prune(s, keep)
       \/ \E d \in SessionId : ChildRow(s, d) \/ (\E k \in Turns : ForkRow(s, d, k, FALSE))
  \/ UNCHANGED vars

Next == BaselineNext /\ UNCHANGED proposal

TypeOK ==
  /\ rows \in [SessionId -> [status : {"absent", "pending", "active", "deleted", "fenced", "disposed", "cleaned"},
                            cut : Slots, pruned : SUBSET CatalogTurnIds]]
  /\ disk \in [SessionId -> [Slots -> [defs : Versions, spill : Versions]]]
  /\ save \in {"new", "admitted", "staged", "done"}
  /\ fork \in [phase : {"idle", "pending", "spill", "defs", "ready", "publishedFailure"},
              src : SessionId, dst : SessionId, pins : SUBSET Turns, pick : Slots,
              mapped : Slots, whole : BOOLEAN, staged : [Slots -> [defs : Versions, spill : Versions]],
              deletedAtAdmission : BOOLEAN, gapAtAdmission : BOOLEAN, staleFallback : BOOLEAN]
  /\ restore \in [phase : {"new", "done", "openedEmptyFork"}, sid : SessionId, defs : Versions, spill : Versions]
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
NoPrunedGapCopy == ~fork.gapAtAdmission
NoFallbackAfterPrune == ~fork.staleFallback
NoTombstonedSave == Tombstoned(Source) => save # "staged"
NoTombstonedCopy == ~fork.deletedAtAdmission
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
