---- MODULE SandboxPersistence_NoInvocationFence ----
EXTENDS Integers, FiniteSets

\* One SessionId; one live state and one checkpoint at a persisted TurnSlot.
\* BlockExecution: a timeout can keep globals (loop/python_exec.clj:722-765).
\* WorkerLifecycle: a replacement has a new WorkerGeneration and does not replay
\* the old InvocationId (python/env.clj:1625-1651).
\* SessionTurnRuntime: one writer lock within the gateway, not on restore
\* (python/env.clj:2478-2493,2698-2714,2902-2924).
CONSTANTS Cases, Targets, Atomic
VARIABLES scenario, step, generation, live, turn, staged, expected, lastCommit,
          notice, target, readState, found, report
vars == <<scenario, step, generation, live, turn, staged, expected, lastCommit,
          notice, target, readState, found, report>>

Names == {"helper", "import", "pickle", "spill"}
AllCases == {"replace", "delete", "empty", "budget", "utf8", "timeout",
             "retired", "stale", "spillFetch", "nameError", "readError", "sourceWriteError",
             "concurrentRead", "spillReadError", "spillDefault"}
Disk == [snap : 0..3, idx : 0..3, blobs : SUBSET (1..3)]
File(s, i, b) == [snap |-> s, idx |-> i, blobs |-> b]
NoFile == File(0, 0, {})
VersionMap == [Names -> 0..3]
NoValues == [n \in Names |-> 0]
Reasons == {"none", "read", "recreate", "not saved", "spill fetch", "spill dependency"}
NoReport == [n \in Names |-> "none"]
Steps == {"start", "block", "capture", "blob", "index", "prune", "live",
          "liveClean", "turnBlob", "turnIndex", "turnSnap", "idle", "oldReply",
          "read", "readingOld", "restore", "done"}

\* Revisions 1/2/3 are old checkpoint/current invocation/successor.
\* One helper deletion or a block that empties the entire namespace.
Contents(r) == [n \in Names |->
    IF r = 2 /\ (scenario = "empty" \/ (scenario \in {"delete", "budget"} /\ n = "helper"))
    THEN 0 ELSE r]
CandidateIndex(r) == IF Contents(r)["spill"] = 0 \/ scenario = "spillFetch"
                     THEN 0 ELSE r
SourceFile(f) == IF f.snap = 2 /\ scenario = "empty" THEN 0 ELSE f.snap
CurrentTarget == IF target = "live" THEN live ELSE turn

Init == /\ p = 0
        /\ scenario \in Cases
        /\ step = "start"
        /\ generation = 1
        /\ live = File(1, 1, {1})
        /\ turn = live
        /\ staged = 0
        /\ expected = 1
        /\ lastCommit = 1
        /\ notice = "none"
        /\ target = "live"
        /\ readState = NoFile
        /\ found = NoValues
        /\ report = NoReport

\* The outcome is known before checkpoint; a timed-out block can have
\* changed globals. This records changes, not a transaction in the guest.
\* loop/python_exec.clj:722-765,903-942; python/env.clj:2510-2537.
BlockOutcome == /\ step = "start"
                /\ step' = "block"
                /\ expected' = IF scenario \in {"retired", "stale"} THEN 1 ELSE 2
                /\ UNCHANGED <<scenario, generation, live, turn, staged,
                               lastCommit, notice, target, readState, found, report>>

\* A retired context cannot snapshot. A guest-budget or host-size reject leaves
\* files alone and does not report a save result to the block today.
\* python/env.clj:1718-1741,2510-2557; loop/python_exec.clj:938-954.
Capture == /\ step = "block"
           /\ LET denied == scenario = "retired" \/ (Atomic /\ scenario = "timeout")
                  over == scenario = "budget" \/ (Atomic /\ scenario = "utf8")
              IN /\ step' = IF scenario = "stale" THEN "oldReply"
                            ELSE IF denied \/ over THEN "idle" ELSE "capture"
                 /\ staged' = IF over THEN -1 ELSE IF denied THEN 0 ELSE 2
                 /\ notice' = IF Atomic /\ over THEN "budget"
                               ELSE IF Atomic /\ scenario = "timeout" THEN "timeout"
                               ELSE "none"
           /\ UNCHANGED <<scenario, generation, live, turn, expected, lastCommit,
                          target, readState, found, report>>

\* Fetch uses the current name and checks the length. A failed transfer is
\* absent from the new index; the guest's unsaved reason stays in the source.
\* python/env.clj:2388-2421; vis_snapshot.py:193-214,240-249.
StageLiveBlob == /\ step = "capture"
                 /\ step' = "blob"
                 /\ live' = [live EXCEPT !.blobs = @ \cup ({CandidateIndex(staged)} \ {0})]
                 /\ UNCHANGED <<scenario, generation, turn, staged, expected,
                                lastCommit, notice, target, readState, found, report>>

\* Nonempty save: host publishes the index and removes old blobs first, then
\* writes snapshot source (python/env.clj:2423-2429,2551-2555).
PublishLiveIndex == /\ step = "blob"
                    /\ step' = "index"
                    /\ live' = IF ~Atomic /\ scenario # "empty"
                               THEN [live EXCEPT !.idx = CandidateIndex(staged)] ELSE live
                    /\ UNCHANGED <<scenario, generation, turn, staged, expected,
                                   lastCommit, notice, target, readState, found, report>>
PruneLive == /\ step = "index"
             /\ step' = "prune"
             /\ live' = IF ~Atomic /\ scenario # "empty"
                        THEN [live EXCEPT !.blobs = @ \cap {live.idx}] ELSE live
             /\ UNCHANGED <<scenario, generation, turn, staged, expected,
                            lastCommit, notice, target, readState, found, report>>

\* A blank snapshot unlinks source first (python/env.clj:2546-2549).
\* PROPOSAL: one publication selects the source and exact blob mapping.
CommitLive == /\ step = "prune"
              /\ scenario # "sourceWriteError"
              /\ step' = "live"
              /\ lastCommit' = staged
              /\ live' = IF Atomic THEN File(staged, CandidateIndex(staged), live.blobs)
                         ELSE [live EXCEPT !.snap = staged]
              /\ UNCHANGED <<scenario, generation, turn, staged, expected,
                             notice, target, readState, found, report>>
\* A failed source replacement leaves the prior source and the new index;
\* the outer checkpoint still mirrors them (env.clj:2551-2557,2698-2714).
SourceWriteError == /\ step = "prune" /\ scenario = "sourceWriteError"
                    /\ step' = "live"
                    /\ UNCHANGED <<scenario, generation, live, turn, staged, expected,
                                   lastCommit, notice, target, readState, found, report>>

\* An independent reader can read old source before the writer publishes the
\* new index. The writer is still alive at that point (env.clj:2903-2911).
StartIndependentRead == /\ step = "blob" /\ scenario = "concurrentRead"
                        /\ step' = "readingOld"
                        /\ readState' = live
                        /\ UNCHANGED <<scenario, generation, live, turn, staged, expected,
                                       lastCommit, notice, target, found, report>>
AdvanceDuringRead == /\ step = "readingOld"
                     /\ step' = "restore"
                     /\ live' = [live EXCEPT !.idx = CandidateIndex(staged)]
                     /\ UNCHANGED <<scenario, generation, turn, staged, expected,
                                    lastCommit, notice, target, readState, found, report>>

ClearOrCollectLive == /\ step = "live"
                     /\ step' = "liveClean"
                     /\ live' = (IF scenario = "empty" THEN File(staged, 0, {})
                                 ELSE File(live.snap, live.idx, live.blobs \cap {live.idx}))
                     /\ UNCHANGED <<scenario, generation, turn, staged, expected,
                                    lastCommit, notice, target, readState, found, report>>

\* The turn mirror holds the same host lock but has separate file writes.
\* A future fork can use this checkpoint after a gateway stop.
\* python/env.clj:2624-2664,2698-2714,2800-2834.
StageTurnBlob == /\ step = "liveClean"
                 /\ step' = "turnBlob"
                 /\ turn' = [turn EXCEPT !.blobs = @ \cup live.blobs]
                 /\ UNCHANGED <<scenario, generation, live, staged, expected,
                                lastCommit, notice, target, readState, found, report>>
PublishTurnIndex == /\ step = "turnBlob"
                    /\ step' = "turnIndex"
                    /\ turn' = IF Atomic THEN turn ELSE [turn EXCEPT !.idx = live.idx]
                    /\ UNCHANGED <<scenario, generation, live, staged, expected,
                                   lastCommit, notice, target, readState, found, report>>
CommitTurn == /\ step = "turnIndex"
              /\ step' = "turnSnap"
              /\ turn' = IF Atomic THEN File(live.snap, live.idx, turn.blobs)
                         ELSE [turn EXCEPT !.snap = live.snap]
              /\ UNCHANGED <<scenario, generation, live, staged, expected,
                             lastCommit, notice, target, readState, found, report>>
CollectTurn == /\ step = "turnSnap"
               /\ step' = "idle"
               /\ turn' = [turn EXCEPT !.blobs = @ \cap {turn.idx}]
               /\ UNCHANGED <<scenario, generation, live, staged, expected,
                              lastCommit, notice, target, readState, found, report>>

\* Profile: a queued old checkpoint loses the writer lock to the next context.
\* A clean successor save is one macro step here. The old job has not started
\* writes. Today the inner disposed-session check skips it; an abandoned guest
\* reply cannot publish (python/env.clj:1597-1609,1729-1741,2510,2698-2703).
\* PROPOSAL: an old candidate may arrive; compare its generation at commit.
SuccessorSaves == /\ step = "oldReply"
                  /\ generation = 1
                  /\ generation' = 2
                  /\ live' = File(3, 3, {3})
                  /\ lastCommit' = 3
                  /\ expected' = 3
                  /\ UNCHANGED <<scenario, step, turn, staged, notice, target,
                                 readState, found, report>>
LateCheckpoint == /\ step = "oldReply"
                  /\ generation = 2
                  /\ step' = "idle"
                  /\ live' = IF generation = 1 THEN File(staged, staged, {staged}) ELSE live
                  /\ UNCHANGED <<scenario, generation, turn, staged, expected,
                                 lastCommit, notice, target, readState, found, report>>

\* Stop the gateway between atomic file operations, or rebuild after a settled
\* save. Model a new owner after the stop, and a fork from the one bounded turn.
\* loop/environment.clj:802-848; paths.clj:330-366.
Restart(t) == /\ step \in {"block", "capture", "blob", "index", "prune", "live",
                           "liveClean", "turnBlob", "turnIndex", "turnSnap", "idle"}
              /\ scenario # "concurrentRead"
              /\ (scenario # "sourceWriteError" \/ step = "idle")
              /\ step' = "read"
              /\ generation' = 3
              /\ target' = t
              /\ UNCHANGED <<scenario, live, turn, staged, expected,
                             lastCommit, notice, readState, found, report>>

\* Source first, spill lookup by name later. The source does not name the
\* expected digest today. With a stopped writer, the two reads can still disagree.
\* python/env.clj:2842-2873,2892-2925; loop/environment.clj:842-864.
ReadSource == /\ step = "read"
              /\ step' = "restore"
              /\ readState' = CurrentTarget
              /\ UNCHANGED <<scenario, generation, live, turn, staged,
                             expected, lastCommit, notice, target, found, report>>

\* Only source entries marked :lost can ask for a spill file (env.clj:2880).
NeedsSpill == Contents(readState.snap)["spill"] # 0
SpillView == IF Atomic THEN readState ELSE CurrentTarget
Unreadable == SourceFile(readState) # 0 /\
              (scenario = "readError" \/ (scenario = "utf8" /\ readState.snap = 2))
Restored(n) == LET r == Contents(readState.snap)[n]
               IN IF Unreadable THEN 0
                  ELSE IF n = "helper" /\ scenario \in {"nameError", "spillDefault"} THEN 0
                  ELSE IF n = "spill" THEN
                         IF scenario # "spillReadError" /\ (NeedsSpill /\ SpillView.idx \in SpillView.blobs)
                         THEN SpillView.idx ELSE 0
                  ELSE r
RestoreReason(n) == IF scenario = "spillReadError" THEN "none"
                    ELSE IF Contents(readState.snap)[n] = 0 \/ Restored(n) # 0 THEN "none"
                    ELSE IF Unreadable THEN IF Atomic THEN "read" ELSE "none"
                    ELSE IF n = "helper" THEN
                        IF scenario = "spillDefault" THEN "spill dependency" ELSE "recreate"
                    ELSE IF n = "spill" THEN
                        IF Atomic /\ scenario = "spillFetch" THEN "spill fetch" ELSE "not saved"
                    ELSE "none"
RestoreAndReport == /\ step = "restore"
                    /\ step' = "done"
                    /\ found' = [n \in Names |-> Restored(n)]
                    /\ report' = [n \in Names |-> RestoreReason(n)]
                    /\ UNCHANGED <<scenario, generation, live, turn, staged,
                                   expected, lastCommit, notice, target, readState>>
Done == /\ step = "done" /\ UNCHANGED vars
BaselineNext == BlockOutcome \/ Capture \/ StageLiveBlob \/ PublishLiveIndex \/ PruneLive \/
        CommitLive \/ SourceWriteError \/ StartIndependentRead \/ AdvanceDuringRead \/ ClearOrCollectLive \/ StageTurnBlob \/ PublishTurnIndex \/ CommitTurn \/ CollectTurn \/
        SuccessorSaves \/ LateCheckpoint \/ (\E t \in Targets : Restart(t)) \/
        ReadSource \/ RestoreAndReport \/ Done
Next == /\ UNCHANGED p /\ BaselineNext

TypeOK == /\ scenario \in AllCases /\ step \in Steps /\ generation \in 1..3
          /\ live \in Disk /\ turn \in Disk /\ readState \in Disk
          /\ staged \in {-1, 0, 2} /\ expected \in 1..3 /\ lastCommit \in 1..3
          /\ notice \in {"none", "budget", "timeout"} /\ target \in {"live", "turn"}
          /\ found \in VersionMap /\ report \in [Names -> Reasons]
NoMixedRestore == step = "done" =>
    \A n \in Names : found[n] # 0 => found[n] = Contents(readState.snap)[n]
NoOldName == step = "done" /\ target = "live" =>
    /\ (\A n \in Names : found[n] = 0 \/ found[n] = Contents(lastCommit)[n])
    /\ (scenario = "budget" /\ staged = -1 /\ notice = "none" /\ expected = 2 =>
       found["helper"] # 1)
NoOldOverwrite == /\ live.snap = lastCommit
                  /\ lastCommit = 3 => live.idx = 3 /\ 3 \in live.blobs
NoTimedOutSave == scenario = "timeout" => live.snap # 2
RestoreFailuresReported == step = "done" =>
    \A n \in Names : Contents(readState.snap)[n] # 0 /\ found[n] = 0 => report[n] # "none"
NoSilentBudgetLoss == staged = -1 => notice = "budget"

\* PROPOSAL. SnapshotRevision is not WorkerGeneration. TurnSlot is a durable
\* turn ID; TurnRunKey is one run at that slot. One SessionId, one TurnSlot.
\* SnapshotForkLifecycle owns destination readiness, fork selection, and prune.
\* Here an interleaved reader and GC represent other clients of the host store.
VARIABLE p
ProposalCases == {"commit", "partial", "empty", "unchanged", "budget", "io",
                  "timedOut", "cancelled", "error", "incompatible", "badSource",
                  "badDigest", "noManifest", "dependency", "oldWorker", "oldRun",
                  "oldInvocation", "oldRef", "oldTurnRef", "deleted", "pin", "missingNative", "oversizeArtifact"}
SessionId == 1
TurnSlot == "turn"
Live == "live"
SnapshotRevision == 1..3
EffectOwner(w, k, i) == [SessionId |-> SessionId, TurnRunKey |-> k,
                        InvocationId |-> i, WorkerGeneration |-> w]
InitialOwner == EffectOwner(1, 1, 1)
SessionEpoch == p.sessionEpoch
SnapshotRef(slot) == IF slot = Live THEN p.liveRef ELSE p.turnRef
SnapshotPin == p.pin
Receipt(state, rev) == [status |-> state, SnapshotRevision |-> rev]
RuntimeId == "selected"
FormatId == "native"
FormatVersion == 1
InitialManifest == [RuntimeId |-> RuntimeId, FormatId |-> FormatId, FormatVersion |-> FormatVersion,
                    SnapshotRevision |-> 1, source |-> 1, value |-> 1, inventory |-> Names]
NewManifest(c) == [InitialManifest EXCEPT !.SnapshotRevision = 2,
                     !.source = IF c \in {"empty", "missingNative"} THEN 0 ELSE 2,
                     !.value = IF c \in {"empty", "partial"} THEN 0 ELSE 2,
                     !.inventory = IF c = "empty" THEN {} ELSE Names]

LegacyVars == <<step, generation, live, turn, staged, expected, lastCommit,
                notice, target, readState, found, report>>
InitProposal == /\ scenario \in Cases
                /\ step = 0 /\ generation = 0 /\ live = 0 /\ turn = 0 /\ staged = 0
                /\ expected = 0 /\ lastCommit = 0 /\ notice = 0
                /\ target = 0 /\ readState = 0 /\ found = 0 /\ report = 0
                /\ p = [phase |-> "prepare", owner |-> InitialOwner,
                        candidate |-> InitialOwner, sessionEpoch |-> 1, expectedEpoch |-> 1,
                        expectedRef |-> 1, expectedTurnRef |-> 1,
                        liveRef |-> 1, turnRef |-> 1,
                        store |-> {1}, pin |-> 0, deleted |-> FALSE,
                        inventory |-> Names, reason |-> "none", restored |-> {}, readRevision |-> 0,
                        losses |-> [n \in Names |-> "none"],
                        tainted |-> FALSE, badCommit |-> FALSE,
                        receipt |-> Receipt("none", 1), delivery |-> Receipt("none", 1)]

\* Capture an authority tuple and expected SnapshotRef. Another host client
\* can change any one authority field, change the ref, or delete the session.
StageProposal == /\ p.phase = "prepare"
                 /\ p' = [p EXCEPT !.phase = "staged", !.candidate = p.owner,
                            !.expectedEpoch = SessionEpoch,
                            !.expectedRef = SnapshotRef(Live), !.expectedTurnRef = SnapshotRef(TurnSlot),
                            !.tainted = scenario \in {"timedOut", "cancelled", "error"},
                            !.store = IF CandidatePresent THEN @ \cup {2} ELSE @]

EnterPublish == /\ p.phase = "staged"
                /\ scenario \notin {"oldWorker", "oldRun", "oldInvocation", "oldRef", "oldTurnRef", "deleted"}
                /\ p' = [p EXCEPT !.phase = "publish"]
RaceOwner == /\ p.phase = "staged"
             /\ scenario \in {"oldWorker", "oldRun", "oldInvocation", "oldRef", "oldTurnRef", "deleted"}
             /\ p' = [p EXCEPT !.phase = "publish",
                        !.owner = CASE scenario = "oldWorker" -> EffectOwner(2, 1, 1)
                                     [] scenario = "oldRun" -> EffectOwner(1, 2, 1)
                                     [] scenario = "oldInvocation" -> EffectOwner(1, 1, 2)
                                     [] OTHER -> @,
                        !.deleted = scenario = "deleted",
                        !.sessionEpoch = IF scenario = "deleted" THEN 2 ELSE @,
                        !.liveRef = CASE scenario = "oldRef" -> 3
                                       [] scenario = "deleted" -> 0
                                       [] OTHER -> @,
                        !.turnRef = CASE scenario = "deleted" -> 0
                                       [] scenario = "oldTurnRef" -> 3
                                       [] OTHER -> @,
                        !.store = IF scenario \in {"oldRef", "oldTurnRef"} THEN @ \cup {3} ELSE @]

Authority == /\ p.candidate.SessionId = p.owner.SessionId
             /\ p.candidate.WorkerGeneration = p.owner.WorkerGeneration
             /\ p.candidate.TurnRunKey = p.owner.TurnRunKey
             /\ p.candidate.InvocationId = p.owner.InvocationId
             /\ p.expectedEpoch = SessionEpoch
             /\ p.expectedRef = SnapshotRef(Live)
             /\ p.expectedTurnRef = SnapshotRef(TurnSlot)
             /\ ~p.deleted
CandidatePresent == scenario \in {"commit", "empty", "partial", "pin", "timedOut", "cancelled", "error",
                                  "oldWorker", "oldRun", "oldInvocation", "oldRef", "oldTurnRef", "deleted",
                                  "missingNative", "oversizeArtifact"}
NativeSourcePresent == "helper" \notin NewManifest(scenario).inventory \/
                       NewManifest(scenario).source = 2
VerifiedCandidate == /\ CandidatePresent /\ NativeSourcePresent /\ scenario # "oversizeArtifact"
Outcome == CASE ~Authority -> "refused"
             [] scenario \in {"budget", "oversizeArtifact"} -> "refused"
             [] scenario = "missingNative" -> "failed"
             [] scenario \in {"timedOut", "cancelled", "error"} -> "refused"
             [] scenario = "io" -> "failed"
             [] scenario \in {"incompatible", "badSource", "badDigest", "noManifest", "dependency"}
                -> "unavailable"
             [] scenario = "unchanged" -> "unchanged"
             [] scenario = "partial" -> "partial"
             [] OTHER -> "committed"
MayPublish == /\ p.candidate.SessionId = p.owner.SessionId
              /\ p.candidate.WorkerGeneration = p.owner.WorkerGeneration
              /\ p.candidate.TurnRunKey = p.owner.TurnRunKey
              /\ p.expectedEpoch = SessionEpoch
              /\ p.expectedRef = SnapshotRef(Live) /\ p.expectedTurnRef = SnapshotRef(TurnSlot) /\ ~p.deleted /\ VerifiedCandidate
              /\ scenario # "timedOut" /\ scenario # "cancelled" /\ scenario # "error"

\* The store transaction selects each SnapshotRef and records the save receipt.
\* Keep both refs unchanged on a refusal. A clear commits a new empty manifest.
PublishProposal == /\ p.phase = "publish"
                   /\ LET commit == MayPublish
                          r == IF commit THEN 2 ELSE p.liveRef
                      IN /\ p' = [p EXCEPT !.phase = "receipt",
                               !.liveRef = r,
                               !.turnRef = IF commit THEN 2 ELSE @,
                               !.store = @,
                               !.receipt = Receipt(Outcome, r),
                               !.badCommit = commit /\ (~Authority \/ p.tainted)]

\* A gateway can stop before it sends the result. Result lookup after a stop
\* uses the durable receipt and not a local success flag or an inferred result.
Deliver == /\ p.phase \in {"receipt", "coldReceipt"}
           /\ p' = [p EXCEPT !.phase = "delivered", !.delivery = p.receipt]
StopBeforeDelivery == /\ p.phase = "receipt"
                      /\ p' = [p EXCEPT !.phase = "coldReceipt"]

\* A refused timeout is not rolled back by just skipping its checkpoint:
\* discard the live worker state before a later admitted invocation can save.
RecoverWorker == /\ p.phase = "delivered" /\ p.tainted
                 /\ p' = [p EXCEPT !.phase = "readyNext", !.tainted = FALSE,
                            !.owner = EffectOwner(2, 1, 2)]
NextInvocation == /\ p.phase \in {"delivered", "readyNext"}
                  /\ scenario \in {"timedOut", "cancelled", "error"}
                  /\ ~p.tainted
                  /\ p' = [p EXCEPT !.phase = "nextSaved", !.liveRef = 3,
                             !.turnRef = 3, !.store = @ \cup {3},
                             !.badCommit = @ \/ p.tainted]

\* Selection and pinning are one host step. A concurrent writer and GC can
\* advance both refs after that step but cannot remove the selected revision.
PinProposal == /\ p.phase \in {"delivered", "nextSaved"}
               /\ ~p.tainted
               /\ (scenario \notin {"timedOut", "cancelled", "error"} \/ p.phase = "nextSaved")
               /\ p' = [p EXCEPT !.phase = "picked", !.pin = SnapshotRef(Live)]
ReplacePinned == /\ p.phase = "picked" /\ scenario = "pin"
                 /\ p' = [p EXCEPT !.phase = "collect", !.liveRef = 3,
                            !.turnRef = 3, !.store = @ \cup {3}]
CollectProposal == /\ p.phase = "collect"
                   /\ p' = [p EXCEPT !.phase = "read",
                              !.store = @ \cap {p.liveRef, p.turnRef, p.pin}]
BeginRead == /\ p.phase = "picked" /\ scenario # "pin"
             /\ p' = [p EXCEPT !.phase = "read"]

\* A manifest with no verified inventory gives a checkpoint-wide reason.
\* If inventory is verified, attribute failures without using artifact bytes.
SnapshotManifest(r) == CASE r = 2 -> NewManifest(scenario)
                        [] r = 3 -> [InitialManifest EXCEPT !.SnapshotRevision = 3,
                                                            !.source = 3, !.value = 3]
                        [] OTHER -> InitialManifest
ReadRevision == SnapshotPin
SelectedManifest == SnapshotManifest(ReadRevision)
ReadFailure == CASE p.pin = 0 -> "unavailable"
                 [] scenario = "noManifest" -> "manifest"
                 [] scenario = "incompatible" -> "format"
                 [] scenario = "badSource" -> "read"
                 [] scenario = "badDigest" -> "digest"
                 [] scenario = "dependency" -> "dependency"
                 [] scenario = "partial" -> "omitted"
                 [] OTHER -> "none"
StopBeforePublish == /\ p.phase = "staged" /\ scenario \in {"commit", "empty"}
                     /\ p' = [p EXCEPT !.phase = "coldReceipt",
                                !.store = @ \cap {p.liveRef, p.turnRef},
                                !.receipt = Receipt("unavailable", p.liveRef)]
ReadProposal == /\ p.phase = "read"
                /\ LET why == ReadFailure
                       known == IF why \in {"unavailable", "manifest"}
                                THEN {} ELSE SelectedManifest.inventory
                   IN p' = [p EXCEPT !.phase = "restored", !.reason = why,
                              !.inventory = known, !.readRevision = ReadRevision,
                              !.losses = [n \in Names |->
                                  IF n \in known /\ why # "none" /\
                                     (why # "omitted" \/ n = "spill") /\
                                     (why # "dependency" \/ n = "helper")
                                  THEN why ELSE "none"],
                              !.restored = CASE why = "none" -> known
                                            [] why = "omitted" -> known \ {"spill"}
                                            [] why = "dependency" -> known \ {"helper"}
                                            [] OTHER -> {}]
ReleaseProposal == /\ p.phase = "restored"
                   /\ p' = [p EXCEPT !.phase = "done", !.pin = 0]
DoneProposal == /\ p.phase = "done" /\ UNCHANGED p
NextProposal == /\ UNCHANGED <<scenario, LegacyVars>>
                /\ (StageProposal \/ EnterPublish \/ RaceOwner \/ PublishProposal \/ Deliver \/ StopBeforeDelivery \/
                     RecoverWorker \/ NextInvocation \/ PinProposal \/ ReplacePinned \/
                     CollectProposal \/ BeginRead \/ StopBeforePublish \/ ReadProposal \/ ReleaseProposal \/ DoneProposal)

ProposalType == /\ scenario \in ProposalCases /\ p.liveRef \in 0..3 /\ p.turnRef \in 0..3
                /\ p.pin \in 0..3 /\ p.store \subseteq SnapshotRevision
                /\ p.inventory \subseteq Names /\ p.restored \subseteq Names
                /\ p.tainted \in BOOLEAN /\ p.badCommit \in BOOLEAN
OwnerAndTimeoutFence == ~p.badCommit
DeleteFence == p.deleted => p.liveRef = 0 /\ p.turnRef = 0
RefsAreWhole == \A r \in {p.liveRef, p.turnRef} \ {0} :
                /\ r \in p.store
                /\ ("helper" \in SnapshotManifest(r).inventory => SnapshotManifest(r).source = r)
PinKeepsRevision == SnapshotPin # 0 => SnapshotPin \in p.store
ReadUsesPin == p.phase = "restored" => p.readRevision = p.pin
ReceiptNamesRetained == p.phase \in {"receipt", "coldReceipt", "delivered"} =>
                         p.receipt.SnapshotRevision = p.liveRef
ReceiptSurvives == p.phase \in {"delivered", "readyNext", "nextSaved", "picked", "collect",
                                "read", "restored", "done"} =>
                  /\ p.delivery = p.receipt /\ p.delivery.status # "none"
RestoreIsReported == p.phase \in {"restored", "done"} =>
                     /\ p.restored \subseteq p.inventory
                     /\ \A n \in p.inventory \ p.restored : p.losses[n] # "none"
                     /\ scenario \in {"noManifest", "deleted"} =>
                         p.inventory = {} /\ p.reason # "none"
                     /\ scenario \in {"incompatible", "badSource", "badDigest"} =>
                         p.restored = {} /\ p.reason # "none"
EmptyDoesNotFallBack == p.phase = "restored" /\ scenario = "empty" /\ p.delivery.status = "committed" =>
                       p.pin = 2 /\ p.restored = {} /\ p.inventory = {}
====
