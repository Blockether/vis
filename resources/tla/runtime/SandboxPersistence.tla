---- MODULE SandboxPersistence ----
EXTENDS Integers, GuestRuntimeIdentity, FiniteSets

\* One SessionId; one live state and one checkpoint at a persisted TurnSlot.
\* BlockExecution: a timeout can keep globals (loop/python_exec.clj:739-784).
\* WorkerLifecycle: a replacement has a new WorkerGeneration and does not replay
\* the old InvocationId (python/env.clj:1634-1663).
\* Save and read use the same snapshot lock (session/checkpoint.clj:211-249,287-293).
\* Read materializes one revision before guest replay (python/env.clj:2885-2898).
CONSTANTS Cases, Targets
VARIABLES scenario, step, generation, live, turn, staged, expected, lastCommit,
          notice, target, readState, found, report
vars == <<scenario, step, generation, live, turn, staged, expected, lastCommit,
          notice, target, readState, found, report>>

Names == {"helper", "import", "pickle", "spill"}
AllCases == {"replace", "delete", "empty", "budget", "utf8", "timeout",
             "retired", "stale", "spillFetch", "nameError", "readError", "sourceWriteError",
             "concurrentRead", "spillReadError", "spillDefault", "legacy"}
Disk == [snap : 0..3, idx : 0..3, blobs : SUBSET (1..3)]
File(s, i, b) == [snap |-> s, idx |-> i, blobs |-> b]
NoFile == File(0, 0, {})
VersionMap == [Names -> 0..3]
NoValues == [n \in Names |-> 0]
Reasons == {"none", "read", "recreate", "not saved", "spill fetch", "spill dependency"}
NoReport == [n \in Names |-> "none"]
Steps == {"start", "block", "capture", "blob", "idle", "oldReply",
          "restore", "done"}

\* Revisions 1/2/3 are old checkpoint/current invocation/successor.
\* One helper deletion or a block that empties the entire namespace.
Contents(r) == [n \in Names |->
    IF (r = 2 /\ (scenario = "empty" \/ (scenario \in {"delete", "budget"} /\ n = "helper"))) \/
       (r = 1 /\ scenario = "legacy" /\ n = "spill") THEN 0 ELSE r]
CandidateIndex(r) == IF Contents(r)["spill"] = 0 \/ scenario = "spillFetch"
                     THEN 0 ELSE r
\* Fault injection: splice unpublished spill data into a selected revision.
\* The normal reader materializes one revision. Removing one current code
\* guard cannot make this splice; the injected view tests the invariant.
SelectedView(fenced, f) == IF ~fenced /\ step = "blob" /\ staged # 0
                          THEN [f EXCEPT !.idx = CandidateIndex(staged), !.blobs = @ \cup ({CandidateIndex(staged)} \ {0})]
                          ELSE f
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
        /\ notice = [text |-> "none", status |-> "none", ref |-> 0]
        /\ target = "live"
        /\ readState = NoFile
        /\ found = NoValues
        /\ report = NoReport

\* The outcome is known before checkpoint; a timed-out block can have
\* changed globals. This records changes, not a transaction in the guest.
\* loop/python_exec.clj:739-784,942-985; python/env.clj:2619-2635.
BlockOutcome == /\ step = "start"
                /\ step' = "block"
                /\ expected' = IF scenario \in {"retired", "stale"} THEN 1 ELSE 2
                /\ UNCHANGED <<scenario, generation, live, turn, staged,
                               lastCommit, notice, target, readState, found, report>>

\* python/env.clj:2626-2635; session/checkpoint.clj:222-233;
\* loop/python_exec.clj:1008-1017. Refusal keeps the old ref and reports it.
Capture == /\ step = "block"
           /\ LET denied == scenario = "retired" \/ scenario = "timeout"
                  over == scenario \in {"budget", "utf8"}
              IN /\ step' = IF scenario = "stale" THEN "oldReply"
                            ELSE IF denied \/ over THEN "idle" ELSE "capture"
                 /\ staged' = IF over THEN -1 ELSE IF denied THEN 0 ELSE 2
                 /\ notice' = [text |-> IF over THEN "budget" ELSE IF scenario = "timeout" THEN "timeout" ELSE "none",
                                 status |-> IF over THEN "refused" ELSE "none",
                                 ref |-> IF over THEN live.snap ELSE 0]
           /\ UNCHANGED <<scenario, generation, live, turn, expected, lastCommit,
                          target, readState, found, report>>

\* Capture through publication holds the snapshot lock. The old replay can
\* start before capture takes that lock, not between staging and publication.
Candidate == File(staged, CandidateIndex(staged), {CandidateIndex(staged)} \ {0})
StageLiveBlob == /\ step = "capture"
                 /\ step' = "blob"
                 /\ UNCHANGED <<scenario, generation, live, turn, staged, expected,
                                lastCommit, notice, target, readState, found, report>>

\* session/checkpoint.clj:61-63,234-244. One catalog write selects both refs.
CommitRefs == /\ step = "blob" /\ scenario # "sourceWriteError"
              /\ step' = IF readState = NoFile THEN "idle" ELSE "restore"
              /\ lastCommit' = staged
              /\ live' = Candidate /\ turn' = Candidate
              /\ UNCHANGED <<scenario, generation, staged, expected, notice, target,
                             readState, found, report>>
SourceWriteError == /\ step = "blob" /\ scenario = "sourceWriteError"
                    /\ step' = "idle"
                    /\ UNCHANGED <<scenario, generation, live, turn, staged, expected,
                                   lastCommit, notice, target, readState, found, report>>

\* session/checkpoint.clj:287-293. Materialize the old revision first. The
\* replay can then overlap the next writer, with no second snapshot read.
StartIndependentRead == /\ step = "block" /\ scenario = "concurrentRead" /\ readState = NoFile
                        /\ readState' = live
                        /\ UNCHANGED <<scenario, step, generation, live, turn, staged, expected,
                                       lastCommit, notice, target, found, report>>

\* session/checkpoint.clj:158-173,214-226. A newer admission changes only the catalog
\* owner here, not the selected ref. The old request still presents its
\* captured owner (1), worker generation and expected revision.
CapturedOwner == [invocation |-> 1, workerGeneration |-> 1]
CatalogOwner == [invocation |-> generation, workerGeneration |-> 1]
SuccessorAdmits == /\ step = "oldReply" /\ generation = 1
                   /\ generation' = 2
                   /\ UNCHANGED <<scenario, step, live, turn, staged, expected,
                                  lastCommit, notice, target, readState, found, report>>
LateCheckpoint(currentOwner) == /\ step = "oldReply" /\ generation = 2
                  /\ step' = "idle"
                  /\ live' = (IF (currentOwner /\ expected = live.snap)
                              THEN File(staged, staged, {staged}) ELSE live)
                  /\ UNCHANGED <<scenario, generation, turn, staged, expected,
                                 lastCommit, notice, target, readState, found, report>>

\* A stop before selection leaves the prior committed catalog.
Restart(t) == /\ step \in {"block", "capture", "blob", "idle"}
              /\ step' = "restore"
              /\ readState' = IF t = "live" THEN SelectedView(TRUE, live)
                              ELSE SelectedView(TRUE, turn)
              /\ generation' = 3
              /\ target' = t
              /\ UNCHANGED <<scenario, live, turn, staged, expected,
                             lastCommit, notice, found, report>>

\* python/env.clj:2893-2898. Only the legacy read uses the guest report's :lost
\* entries to select spill files. The current read restores files from the
\* manifest before it reads the report.
\* NeedsSpill records which spill the reader can restore in each case.
NeedsSpill == Contents(readState.snap)["spill"] # 0
SpillView == readState
Unreadable == SourceFile(readState) # 0 /\
              (scenario = "readError" \/ (scenario = "utf8" /\ readState.snap = 2))
Restored(n) == LET r == Contents(readState.snap)[n]
               IN IF Unreadable THEN 0
                  ELSE IF n = "helper" /\ scenario \in {"nameError", "spillDefault"} THEN 0
                  ELSE IF n = "spill" THEN
                         IF scenario # "spillReadError" /\ (NeedsSpill /\ SpillView.idx \in SpillView.blobs)
                         THEN SpillView.idx ELSE 0
                  ELSE r
RestoreReason(n) == IF Contents(readState.snap)[n] = 0 \/ Restored(n) # 0 THEN "none"
                    ELSE IF Unreadable THEN "read"
                    ELSE IF n = "helper" THEN
                        IF scenario = "spillDefault" THEN "spill dependency" ELSE "recreate"
                    ELSE IF n = "spill" THEN
                        IF scenario = "spillFetch" THEN "spill fetch" ELSE "not saved"
                    ELSE "none"
RestoreAndReport == /\ step = "restore"
                    /\ step' = "done"
                    /\ found' = [n \in Names |-> Restored(n)]
                    /\ report' = [n \in Names |-> RestoreReason(n)]
                    /\ UNCHANGED <<scenario, generation, live, turn, staged,
                                   expected, lastCommit, notice, target, readState>>
Done == /\ step = "done" /\ UNCHANGED vars
BaselineNext == BlockOutcome \/ Capture \/ StageLiveBlob \/ CommitRefs \/ SourceWriteError \/
        StartIndependentRead \/
        SuccessorAdmits \/ LateCheckpoint(CapturedOwner = CatalogOwner) \/ (\E t \in Targets : Restart(t)) \/
        RestoreAndReport \/ Done
Next == /\ UNCHANGED p /\ BaselineNext

TypeOK == /\ scenario \in AllCases /\ step \in Steps /\ generation \in 1..3
          /\ live \in Disk /\ turn \in Disk /\ readState \in Disk
          /\ staged \in {-1, 0, 2} /\ expected \in 1..3 /\ lastCommit \in 1..3
          /\ notice \in [text : {"none", "budget", "timeout"}, status : {"none", "refused"}, ref : 0..3]
          /\ target \in {"live", "turn"}
          /\ found \in VersionMap /\ report \in [Names -> Reasons]
NoMixedRestore == step = "done" =>
    \A n \in Names : found[n] # 0 => found[n] = Contents(readState.snap)[n]
NoOldName == step = "done" /\ target = "live" /\ scenario # "concurrentRead" =>
    /\ (\A n \in Names : found[n] = 0 \/ found[n] = Contents(lastCommit)[n])
    /\ (scenario = "budget" /\ staged = -1 /\ notice.text = "none" /\ expected = 2 =>
       found["helper"] # 1)
NoOldOverwrite == /\ live.snap = lastCommit
                  /\ lastCommit = 3 => live.idx = 3 /\ 3 \in live.blobs
NoTimedOutSave == scenario = "timeout" => live.snap # 2
RestoreFailuresReported == step = "done" =>
    \A n \in Names : Contents(readState.snap)[n] # 0 /\ found[n] = 0 => report[n] # "none"
NoSilentBudgetLoss == staged = -1 => notice.text = "budget"
RefusalNamesRetainedRevision == staged = -1 =>
    /\ notice.status = "refused" /\ notice.ref = live.snap /\ notice.ref = lastCommit

\* PROPOSAL. SnapshotRevision is not WorkerGeneration. TurnSlot is a durable
\* turn ID; TurnRunKey is one run at that slot. One SessionId, one TurnSlot.
\* SnapshotForkLifecycle owns destination readiness, fork selection, and prune.
\* Here an interleaved reader and GC represent other clients of the host store.
VARIABLE p
ProposalCases == {"commit", "partial", "empty", "unchanged", "budget", "io",
                  "timedOut", "cancelled", "error", "settledError", "unsettledError",
                  "cancelledError", "staleError", "incompatible", "badSource",
                  "badDigest", "noManifest", "dependency", "oldWorker", "oldRun",
                  "oldInvocation", "oldRef", "oldTurnRef", "deleted", "pin", "missingNative", "oversizeArtifact",
                  "wrongRuntime", "wrongFormat", "wrongVersion", "wrongArtifact"}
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
RuntimeId == p.sessionPin[1]
FormatId == GuestFormat(RuntimeId)
FormatVersion == 1
InitialManifest == [RuntimeId |-> RuntimeId, FormatId |-> FormatId,
                    FormatVersion |-> FormatVersion,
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
                /\ \E runtime \in GuestIds :
                   p = [phase |-> "prepare", owner |-> InitialOwner,
                        sessionPin |-> GuestPin(runtime, 1), reopenPin |-> GuestPin(runtime, 1),
                        candidate |-> InitialOwner, sessionEpoch |-> 1, expectedEpoch |-> 1,
                        expectedRef |-> 1, expectedTurnRef |-> 1,
                        liveRef |-> 1, turnRef |-> 1,
                        store |-> {1}, pin |-> 0, deleted |-> FALSE,
                        inventory |-> Names, reason |-> "none", restored |-> {}, readRevision |-> 0,
                        losses |-> [n \in Names |-> "none"],
                        cancelled |-> FALSE, tainted |-> FALSE, badCommit |-> FALSE,
                        receipt |-> Receipt("none", 1), delivery |-> Receipt("none", 1)]

GuestError == scenario \in {"settledError", "unsettledError", "cancelledError", "staleError"}
GuestReturned == scenario \in {"settledError", "cancelledError", "staleError"}
GuestErrorCapture == GuestReturned /\ CapturesGuestError(RuntimeId)
DiscardOutcome == scenario \in {"timedOut", "cancelled", "error"}
                  \/ (GuestError /\ ~GuestErrorCapture)
CanReuseAfterRecovery == DiscardOutcome \/ scenario = "cancelledError"

\* Capture an authority tuple and expected SnapshotRef. Another host client
\* can change any one authority field, change the ref, or delete the session.
StageProposal == /\ p.phase = "prepare"
                 /\ p' = [p EXCEPT !.phase = "staged", !.candidate = p.owner,
                            !.expectedEpoch = SessionEpoch,
                            !.expectedRef = SnapshotRef(Live), !.expectedTurnRef = SnapshotRef(TurnSlot),
                            !.tainted = DiscardOutcome,
                            !.store = IF CandidatePresent THEN @ \cup {2} ELSE @]

EnterPublish == /\ p.phase = "staged"
                /\ scenario \notin {"oldWorker", "oldRun", "oldInvocation", "oldRef", "oldTurnRef", "deleted", "cancelledError", "staleError"}
                /\ p' = [p EXCEPT !.phase = "publish"]
CancelAfterStage == /\ p.phase = "staged" /\ scenario = "cancelledError"
                    /\ p' = [p EXCEPT !.phase = "publish", !.cancelled = TRUE, !.tainted = TRUE]
RaceOwner == /\ p.phase = "staged"
             /\ scenario \in {"oldWorker", "oldRun", "oldInvocation", "oldRef", "oldTurnRef", "deleted", "staleError"}
             /\ p' = [p EXCEPT !.phase = "publish",
                        !.owner = CASE scenario \in {"oldWorker", "staleError"} -> EffectOwner(2, 1, 1)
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

AuthorityExceptWorker == /\ p.candidate.SessionId = p.owner.SessionId
             /\ p.candidate.TurnRunKey = p.owner.TurnRunKey
             /\ p.candidate.InvocationId = p.owner.InvocationId
             /\ p.expectedEpoch = SessionEpoch
             /\ p.expectedRef = SnapshotRef(Live)
             /\ p.expectedTurnRef = SnapshotRef(TurnSlot)
             /\ ~p.deleted
Authority == AuthorityExceptWorker /\ p.candidate.WorkerGeneration = p.owner.WorkerGeneration
CandidatePresent == GuestError \/ scenario \in {"commit", "empty", "partial", "pin", "timedOut", "cancelled", "error",
                                  "oldWorker", "oldRun", "oldInvocation", "oldRef", "oldTurnRef", "deleted",
                                  "missingNative", "oversizeArtifact"}
NativeSourcePresent == "helper" \notin NewManifest(scenario).inventory \/
                       NewManifest(scenario).source = 2
VerifiedCandidate == /\ CandidatePresent /\ NativeSourcePresent /\ scenario # "oversizeArtifact"
Outcome == CASE ~Authority -> "refused"
             [] scenario \in {"budget", "oversizeArtifact"} -> "refused"
             [] scenario = "missingNative" -> "failed"
             [] DiscardOutcome \/ p.cancelled -> "refused"
             [] scenario = "io" -> "failed"
             [] scenario \in {"incompatible", "badSource", "badDigest", "noManifest", "dependency",
                             "wrongRuntime", "wrongFormat", "wrongVersion", "wrongArtifact"} -> "unavailable"
             [] scenario = "unchanged" -> "unchanged"
             [] scenario = "partial" \/ GuestErrorCapture -> "partial"
             [] OTHER -> "committed"
CanPublish(authority, eligible) == authority /\ VerifiedCandidate /\ eligible
EligibleOutcome == ~DiscardOutcome /\ ~p.cancelled

\* The store transaction selects each SnapshotRef and records the save receipt.
\* Keep both refs unchanged on a refusal. A clear commits a new empty manifest.
PublishWith(authority, eligible) == /\ p.phase = "publish"
                   /\ LET commit == CanPublish(authority, eligible)
                          r == IF commit THEN 2 ELSE p.liveRef
                      IN /\ p' = [p EXCEPT !.phase = "receipt",
                               !.liveRef = r,
                               !.turnRef = IF commit THEN 2 ELSE @,
                               !.store = @,
                               !.receipt = Receipt(Outcome, r),
                               !.badCommit = commit /\ (~Authority \/ p.tainted)]
PublishIf(authority) == PublishWith(authority, EligibleOutcome)
PublishProposal == PublishIf(Authority)

\* A gateway can stop before it sends the result. Result lookup after a stop
\* uses the durable receipt and not a local success flag or an inferred result.
Deliver == /\ p.phase \in {"receipt", "coldReceipt"}
           /\ p' = [p EXCEPT !.phase = "delivered", !.delivery = p.receipt]
StopBeforeDelivery == /\ p.phase = "receipt"
                      /\ p' = [p EXCEPT !.phase = "coldReceipt"]

\* A discarded invocation is not rolled back by just skipping its checkpoint:
\* discard the live worker state before a later admitted invocation can save.
RecoverWorker == /\ p.phase = "delivered" /\ p.tainted
                 /\ p' = [p EXCEPT !.phase = "readyNext", !.tainted = FALSE,
                            !.owner = EffectOwner(2, 1, 2)]
NextInvocation == /\ p.phase \in {"delivered", "readyNext"}
                  /\ CanReuseAfterRecovery
                  /\ ~p.tainted
                  /\ p' = [p EXCEPT !.phase = "nextSaved", !.liveRef = 3,
                             !.turnRef = 3, !.store = @ \cup {3},
                             !.badCommit = @ \/ p.tainted]

\* Selection and pinning are one host step. A concurrent writer and GC can
\* advance both refs after that step but cannot remove the selected revision.
PinProposal == /\ p.phase \in {"delivered", "nextSaved"}
               /\ ~p.tainted
               /\ (~CanReuseAfterRecovery \/ p.phase = "nextSaved")
               /\ p' = [p EXCEPT !.phase = "picked", !.pin = SnapshotRef(Live)]
ReplacePinned == /\ p.phase = "picked" /\ scenario = "pin"
                 /\ p' = [p EXCEPT !.phase = "collect", !.liveRef = 3,
                            !.turnRef = 3, !.store = @ \cup {3}]
CollectProposal == /\ p.phase = "collect"
                   /\ p' = [p EXCEPT !.phase = "read",
                              !.store = @ \cap {p.liveRef, p.turnRef, p.pin}]
BeginRead == /\ p.phase = "picked" /\ scenario # "pin"
             /\ p' = [p EXCEPT !.phase = "read",
                            !.reopenPin = IF scenario = "wrongArtifact" THEN GuestPin(RuntimeId, 2) ELSE @]

\* A manifest with no verified inventory gives a checkpoint-wide reason.
\* If inventory is verified, attribute failures without using artifact bytes.
SnapshotManifest(r) == CASE r = 2 -> NewManifest(scenario)
                        [] r = 3 -> [InitialManifest EXCEPT !.SnapshotRevision = 3,
                                                            !.source = 3, !.value = 3]
                        [] OTHER -> InitialManifest
ReadRevision == SnapshotPin
ReadManifest(r) == [SnapshotManifest(r) EXCEPT
                      !.RuntimeId = IF scenario = "wrongRuntime" THEN OtherGuest(RuntimeId) ELSE @,
                      !.FormatId = IF scenario = "wrongFormat" THEN GuestFormat(OtherGuest(RuntimeId)) ELSE @,
                      !.FormatVersion = IF scenario = "wrongVersion" THEN 2 ELSE @]
SelectedManifest == ReadManifest(ReadRevision)
ReadFailure(checkRuntime) == CASE p.pin = 0 -> "unavailable"
                 [] p.reopenPin # p.sessionPin -> "artifact"
                 [] scenario = "noManifest" -> "manifest"
                 [] checkRuntime /\ SelectedManifest.RuntimeId # RuntimeId -> "runtime"
                 [] SelectedManifest.FormatId # FormatId \/ SelectedManifest.FormatVersion # FormatVersion \/
                    scenario = "incompatible" -> "format"
                 [] scenario = "badSource" -> "read"
                 [] scenario = "badDigest" -> "digest"
                 [] scenario = "dependency" -> "dependency"
                 [] scenario = "partial" -> "omitted"
                 [] OTHER -> "none"
StopBeforePublish == /\ p.phase = "staged" /\ scenario \in {"commit", "empty", "settledError"}
                     /\ p' = [p EXCEPT !.phase = "coldReceipt",
                                !.store = @ \cap {p.liveRef, p.turnRef},
                                !.receipt = Receipt("unavailable", p.liveRef)]
ReadIf(checkRuntime) == /\ p.phase = "read"
                /\ LET why == ReadFailure(checkRuntime)
                       known == IF why \in {"unavailable", "manifest", "artifact", "runtime", "format"}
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
ReadProposal == ReadIf(TRUE)
ReleaseProposal == /\ p.phase = "restored"
                   /\ p' = [p EXCEPT !.phase = "done", !.pin = 0]
DoneProposal == /\ p.phase = "done" /\ UNCHANGED p
CommonProposalNext == StageProposal \/ EnterPublish \/ CancelAfterStage \/ RaceOwner \/ Deliver \/ StopBeforeDelivery \/
                      RecoverWorker \/ NextInvocation \/ PinProposal \/ ReplacePinned \/
                      CollectProposal \/ BeginRead \/ StopBeforePublish \/ ReleaseProposal \/ DoneProposal
NextProposal == /\ UNCHANGED <<scenario, LegacyVars>>
                /\ (CommonProposalNext \/ PublishProposal \/ ReadProposal)

ProposalType == /\ scenario \in ProposalCases /\ p.liveRef \in 0..3 /\ p.turnRef \in 0..3
                /\ p.pin \in 0..3 /\ p.store \subseteq SnapshotRevision
                /\ p.inventory \subseteq Names /\ p.restored \subseteq Names
                /\ p.tainted \in BOOLEAN /\ p.badCommit \in BOOLEAN /\ p.cancelled \in BOOLEAN
                /\ p.sessionPin \in {GuestPin(r, 1) : r \in GuestIds}
                /\ p.reopenPin \in {GuestPin(RuntimeId, v) : v \in 1..2}
RestoreMatchesRuntime == p.phase \in {"restored", "done"} =>
    /\ (scenario = "wrongRuntime" => p.restored = {} /\ p.reason = "runtime")
    /\ (scenario \in {"wrongFormat", "wrongVersion"} => p.restored = {} /\ p.reason = "format")
    /\ (p.restored # {} =>
           LET m == ReadManifest(p.readRevision) IN
               /\ m.RuntimeId = RuntimeId /\ m.FormatId = FormatId /\ m.FormatVersion = FormatVersion)
    /\ (p.reopenPin # p.sessionPin => p.restored = {} /\ p.reason = "artifact")
OwnerAndTimeoutFence == ~p.badCommit
SettledErrorIsPartial == (scenario = "settledError" /\ p.phase = "receipt" /\ CapturesGuestError(RuntimeId)) =>
                         p.liveRef = 2 /\ p.turnRef = 2 /\ p.receipt = Receipt("partial", 2)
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
