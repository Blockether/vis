---- MODULE JailArtifact ----
EXTENDS Naturals, FiniteSets

\* JailOwnerReap owns owner matching and native cleanup. Its input is OwnerRecord,
\* not a library path (sandbox/jail.clj:244-280,299-315).
\* ShellPtyHandles, McpStdio and WorkerLifecycle own the users of the process pin.
\* JailEgress owns how the provider uses an admitted network policy.
VARIABLES b, s

\* TODAY: a versioned Python store. Two callers share one JVM monitor.
\* A different process can win an atomic move or prune an older version.
Callers == {"a", "b"}
OldSteps == {"idle", "selected", "claim-done", "returned", "missing"}
ProvisionSteps == {"download", "stage", "move", "check"}
ColdSteps == ProvisionSteps \cup {"idle", "wait", "selected", "returned", "refused"}
BaselineInit ==
    /\ s = "unused"
    /\ b = [pc |-> [w \in Callers |-> "idle"], lock |-> "none",
            newTree |-> "absent", archiveHasLib |-> FALSE,
            oldTree |-> TRUE, oldRead |-> "idle", oldClaim |-> FALSE,
            gcJudged |-> FALSE]

BaselineTypeOK ==
    /\ b.pc \in [Callers -> ColdSteps]
    /\ b.lock \in Callers \cup {"none"}
    /\ b.newTree \in {"absent", "complete", "incomplete"}
    /\ b.archiveHasLib \in BOOLEAN
    /\ b.oldTree \in BOOLEAN
    /\ b.oldRead \in OldSteps
    /\ b.oldClaim \in BOOLEAN
    /\ b.gcJudged \in BOOLEAN

\* python/runtime.clj:171-187: resolve, or lock and recheck.
FastCheck(w) ==
    /\ b.pc[w] = "idle"
    /\ b' = [b EXCEPT !.pc[w] = IF b.newTree = "complete" THEN "selected" ELSE "wait"]
LockAndRecheck(w, free) ==
    /\ b.pc[w] = "wait" /\ free
    /\ b' = [b EXCEPT !.lock = IF b.newTree = "complete" THEN "none" ELSE w,
                     !.pc[w] = IF b.newTree = "complete" THEN "selected" ELSE "download"]

\* python/runtime.clj:85-135,187-198: private download and unpack. Failure
\* ends this call. In the model a retry is a different caller.
Download(w) ==
    /\ b.pc[w] = "download"
    /\ b' = [b EXCEPT !.pc[w] = "stage"]
Unpack(w, hasLib) ==
    /\ b.pc[w] = "stage"
    /\ b' = [b EXCEPT !.pc[w] = "move", !.archiveHasLib = hasLib]
InstallFails(w) ==
    /\ b.lock = w /\ b.pc[w] \in {"download", "stage", "move"}
    /\ b' = [b EXCEPT !.pc[w] = "refused", !.lock = "none"]

\* python/runtime.clj:107-123,199-203: move or lose; the final file check
\* decides. A successful untar need not contain the expected library file.
Move(w) ==
    /\ b.pc[w] = "move"
    /\ b' = [b EXCEPT !.pc[w] = "check",
                     !.newTree = IF b.newTree # "absent" THEN b.newTree
                                 ELSE IF b.archiveHasLib THEN "complete" ELSE "incomplete"]
MoveFails(w) ==
    /\ b.pc[w] = "move"
    /\ b' = [b EXCEPT !.pc[w] = "check"]
OtherPublisher ==
    /\ b.newTree = "absent"
    /\ b' = [b EXCEPT !.newTree = "complete"]
CheckFile(w, requireFile) ==
    /\ b.pc[w] = "check"
    /\ b' = [b EXCEPT !.lock = "none",
                     !.pc[w] = IF b.newTree = "complete" \/ ~requireFile
                               THEN "selected" ELSE "refused"]
ColdClaimAndReturn(w) ==
    /\ b.pc[w] = "selected"
    /\ b' = [b EXCEPT !.pc[w] = "returned"]

\* python/runtime.clj:73-77,152-173 and paths.clj:488-506.
\* The old caller selects a path before it holds a claim. A failed claim
\* does not stop the return of that path.
OldResolve ==
    /\ b.oldTree /\ b.oldRead = "idle"
    /\ b' = [b EXCEPT !.oldRead = "selected"]
OldClaim(gotLock) ==
    /\ b.oldRead = "selected"
    /\ b' = [b EXCEPT !.oldClaim = b.oldTree /\ gotLock, !.oldRead = "claim-done"]
\* Returning `library` does not recheck the file. Observe availability here.
OldReturn ==
    /\ b.oldRead = "claim-done"
    /\ b' = [b EXCEPT !.oldRead = IF b.oldTree THEN "returned" ELSE "missing"]

\* foundation/housekeeping.clj:315-369,371-410,694-716.
\* Old is not the other process's pin or latest version, and is old enough.
\* The judgement and deletion share a JVM lock, not a cross-process lock.
JudgeOld ==
    /\ b.oldTree /\ ~b.oldClaim /\ ~b.gcJudged
    /\ b' = [b EXCEPT !.gcJudged = TRUE]
DeleteOld ==
    /\ b.oldTree /\ b.gcJudged
    /\ b' = [b EXCEPT !.oldTree = FALSE]

ColdStep == OtherPublisher \/ \E w \in Callers :
    FastCheck(w) \/ LockAndRecheck(w, b.lock = "none") \/ Download(w) \/ InstallFails(w)
    \/ (\E hasLib \in BOOLEAN : Unpack(w, hasLib))
    \/ Move(w) \/ MoveFails(w) \/ CheckFile(w, TRUE) \/ ColdClaimAndReturn(w)
ColdNext == (ColdStep \/ UNCHANGED b) /\ UNCHANGED s
BaselineNext == (ColdStep \/ OldResolve \/ JudgeOld \/ DeleteOld \/ OldReturn
                 \/ (\E gotLock \in BOOLEAN : OldClaim(gotLock))
                 \/ UNCHANGED b) /\ UNCHANGED s
ReturnHasLibrary == b.oldRead # "missing"
ColdReturnHasLibrary == (\E w \in Callers : b.pc[w] = "returned") => b.newTree = "complete"
OldClaimKept == b.oldClaim => b.oldTree
ClaimedReturnHasLibrary == b.oldClaim => b.oldRead # "missing"
OneProvisioner == Cardinality({w \in Callers : b.pc[w] \in ProvisionSteps}) <= 1

\* PROPOSAL: two digest identities and two host process incarnations.
\* A profile is a contract, not an inference from exported symbols.
Digests == {"old", "new"}
Hosts == {"oldHost", "newHost"}
Platforms == {"linux", "darwin", "windows"}
PolicyProfiles == {"live", "signals", "copy"}
Profiles == {<<"linux", "live">>, <<"linux", "signals">>,
             <<"darwin", "live">>, <<"windows", "copy">>}
Fields == {"lifecycle", "live-path", "signal-scope", "copy-in"}
InputKeys == Fields \cup {"unknown-wire-key"}
Stages == {"none", "bad", "good", "verified", "rejected"}
FallbackReasons == {"missing-provider", "failed-load", "native-failure"}
LaunchEvidence == {"none", "confined", "unconfined", "refused", "unknown-refused",
                   "no-provider", "load-refused", "native-refused", "bad-receipt",
                   "unsupported", "unknown-key", "fallback"} \cup FallbackReasons
StoreTransactions == {"select", "rollback", "gc-old", "gc-new"}
GcKind(d) == IF d = "old" THEN "gc-old" ELSE "gc-new"

ProposedInit ==
    /\ b = "unused"
    /\ \E pair \in Profiles :
        s = [host |-> pair, stage |-> "none", installed |-> {"old"},
             digestOK |-> {"old"}, receipts |-> {<<"old", pair[1], pair[2]>>},
             selection |-> "old", backup |-> "none",
             first |-> [g \in Hosts |-> IF g = "oldHost" THEN "old" ELSE "none"],
             pin |-> [g \in Hosts |-> IF g = "oldHost" THEN "old" ELSE "none"],
             dead |-> {}, launch |-> "none", ownerRecord |-> TRUE,
             oldResources |-> TRUE, lock |-> "none", load |-> "none",
             pointerCommitOK |-> TRUE]

ProposedTypeOK ==
    /\ s.host \in Profiles /\ s.stage \in Stages
    /\ s.installed \subseteq Digests /\ s.digestOK \subseteq Digests
    /\ s.receipts \subseteq (Digests \X Platforms \X PolicyProfiles)
    /\ s.selection \in Digests /\ s.backup \in Digests \cup {"none"}
    /\ s.first \in [Hosts -> Digests \cup {"none"}]
    /\ s.pin \in [Hosts -> Digests \cup {"none"}]
    /\ s.dead \subseteq Hosts /\ s.launch \in LaunchEvidence
    /\ s.ownerRecord \in BOOLEAN /\ s.oldResources \in BOOLEAN
    /\ s.lock \in StoreTransactions \cup {"none"}
    /\ s.load \in Digests \cup {"none", "failed"}
    /\ s.pointerCommitOK \in BOOLEAN

\* PROPOSAL 3.1: check the bytes before an atomic, immutable publish.
\* Bad input, rejection and loss of staging do not touch the live store.
StageNew(good) ==
    /\ s.stage = "none" /\ "new" \notin s.installed
    /\ s' = [s EXCEPT !.stage = IF good THEN "good" ELSE "bad"]
VerifyDigest ==
    /\ s.stage \in {"good", "bad"}
    /\ s' = [s EXCEPT !.stage = IF s.stage = "good" THEN "verified" ELSE "rejected"]
LoseStage ==
    /\ s.stage # "none"
    /\ s' = [s EXCEPT !.stage = "none"]
PublishArtifact(requireVerified) ==
    /\ s.stage \in {"good", "bad", "verified"} /\ "new" \notin s.installed
    /\ s.lock = "none" /\ requireVerified
    /\ s' = [s EXCEPT !.installed = @ \cup {"new"}, !.stage = "none",
                     !.digestOK = IF s.stage = "verified" THEN @ \cup {"new"} ELSE @]

\* PROPOSAL 3.1: a passing CI probe gives a receipt for its own exact tuple.
\* A failed probe gives no receipt. Other platforms and profiles can pass.
PassProbe(pair) ==
    /\ "new" \in s.installed \cap s.digestOK
    /\ s' = [s EXCEPT !.receipts = @ \cup {<<"new", pair[1], pair[2]>>}]

\* PROPOSAL 3.1: selection is for the next process. Keep a rollback target.
\* Prepare under a store lock, then commit both pointers together or fail.
PreparePointer(op) ==
    /\ s.lock = "none"
    /\ \/ op = "select" /\ "new" \in s.installed \cap s.digestOK /\ s.selection = "old"
       \/ op = "rollback" /\ s.backup \in s.installed /\ s.backup # s.selection
    /\ s' = [s EXCEPT !.lock = op]
CommitPointer(nextBackup) ==
    /\ s.lock \in {"select", "rollback"}
    /\ s' = [s EXCEPT !.backup = nextBackup, !.lock = "none",
                     !.selection = IF s.lock = "select" THEN "new" ELSE s.backup,
                     !.pointerCommitOK = nextBackup = s.selection]
AbortStoreTxn ==
    /\ s.lock # "none"
    /\ s' = [s EXCEPT !.lock = "none"]
DropRollback ==
    /\ s.backup # "none" /\ s.lock = "none"
    /\ s' = [s EXCEPT !.backup = "none"]

Running(g) == s.pin[g] # "none" /\ g \notin s.dead
Claimed(d) == s.load = d \/ (\E g \in Hosts : Running(g) /\ s.pin[g] = d)
\* PROPOSAL 3.1, Jail.java:66-89,333-345. Check selection and take a
\* provisional claim under the same lock as GC. Release the store lock
\* before native loading, but keep the claim until binding or failure.
BeginLoad(fresh) ==
    /\ s.lock = "none" /\ s.load \notin Digests /\ "newHost" \notin s.dead
    /\ s.selection \in s.installed \cap s.digestOK /\ fresh
    /\ s' = [s EXCEPT !.load = s.selection]
BindGeneration ==
    /\ s.load \in Digests /\ "newHost" \notin s.dead
    /\ s' = [s EXCEPT !.pin["newHost"] = s.load, !.load = "none",
                     !.first["newHost"] = IF @ = "none" THEN s.load ELSE @]
LoadFails ==
    /\ s.load \in Digests
    /\ s' = [s EXCEPT !.load = "failed"]
StopHost(g) ==
    /\ Running(g) \/ (g = "newHost" /\ s.load \in Digests /\ g \notin s.dead)
    /\ s' = [s EXCEPT !.dead = @ \cup {g},
                     !.load = IF g = "newHost" THEN "none" ELSE @]
Collect(d, keepSelection, keepRollback, keepClaim) ==
    /\ s.lock = "none" /\ d \in s.installed /\ keepSelection /\ keepRollback /\ keepClaim
    /\ s' = [s EXCEPT !.lock = GcKind(d)]
CommitGc(d) ==
    /\ s.lock = GcKind(d)
    /\ s' = [s EXCEPT !.lock = "none", !.installed = @ \ {d},
                     !.digestOK = @ \ {d}, !.receipts = {k \in @ : k[1] # d}]

\* PROPOSAL 3.1, sandbox/jail.clj:677-714. Only enabled policy needs a receipt.
\* No weaker profile or process creation route can satisfy an enabled policy.
ExactReceipt(g) == <<s.pin[g], s.host[1], s.host[2]>> \in s.receipts
\* Check known fields against the profile; do not silently drop an unknown key.
ProfileAllows(f) ==
    \/ f = "lifecycle"
    \/ f = "live-path" /\ s.host[2] \in {"live", "signals"}
    \/ f = "signal-scope" /\ s.host[2] = "signals"
    \/ f = "copy-in" /\ s.host[2] = "copy"
    \/ f \notin Fields  \* The parser, not the profile, must reject this case.
CanRequest(g) == g \notin s.dead /\ s.launch \notin FallbackReasons
HasProvider(g) == Running(g) /\ s.pin[g] \in s.installed
ManagedLaunch(g, f, acceptReceipt, acceptField, knownKey) ==
    /\ CanRequest(g) /\ HasProvider(g) /\ f \in InputKeys
    /\ acceptReceipt /\ acceptField /\ knownKey
    /\ s' = [s EXCEPT !.launch = CASE ~ExactReceipt(g) -> "bad-receipt"
                                  [] f \notin Fields -> "unknown-key"
                                  [] ~ProfileAllows(f) -> "unsupported"
                                  [] OTHER -> "confined"]
RejectEnabled(g, f) ==
    /\ CanRequest(g)
    /\ (~HasProvider(g) \/ ~ExactReceipt(g) \/ ~ProfileAllows(f) \/ f \notin Fields)
    /\ s' = [s EXCEPT !.launch = CASE f \notin Fields -> "unknown-refused"
                                  [] HasProvider(g) -> "refused"
                                  [] g = "newHost" /\ s.load = "failed" -> "failed-load"
                                  [] OTHER -> "missing-provider"]
NativeLaunchFails(g, f) ==
    /\ CanRequest(g) /\ HasProvider(g) /\ ExactReceipt(g)
    /\ f \in Fields /\ ProfileAllows(f)
    /\ s' = [s EXCEPT !.launch = "native-failure"]

\* Settle the one enabled request that failed. Do not retry without a policy.
SettleFailedLaunch(reason, outcome, permitFallback) ==
    /\ reason \in FallbackReasons /\ s.launch = reason
    /\ outcome = "refuse" \/ (outcome = "fallback" /\ permitFallback)
    /\ s' = [s EXCEPT !.launch = IF outcome = "fallback" THEN "fallback"
                  ELSE CASE reason = "missing-provider" -> "no-provider"
                         [] reason = "failed-load" -> "load-refused"
                         [] OTHER -> "native-refused"]
ManagedUnconfined(g) ==
    /\ CanRequest(g) /\ HasProvider(g)
    /\ s' = [s EXCEPT !.launch = "unconfined"]

\* PROPOSAL 3.1, sandbox/jail.clj:299-315. An old OwnerRecord and its
\* resources survive the old process and do not hold its artifact claim.
\* Success may use a different digest. Failure leaves the owner record.
SweepOld ==
    /\ "oldHost" \in s.dead /\ HasProvider("newHost")
    /\ s.ownerRecord /\ s.oldResources
    /\ s' = [s EXCEPT !.oldResources = FALSE]
ForgetOld(clean) ==
    /\ "oldHost" \in s.dead /\ HasProvider("newHost")
    /\ s.ownerRecord /\ clean
    /\ s' = [s EXCEPT !.ownerRecord = FALSE]

ProposedStep ==
    \/ (\E good \in BOOLEAN : StageNew(good)) \/ VerifyDigest \/ LoseStage
    \/ PublishArtifact(s.stage = "verified")
    \/ (\E pair \in Profiles : PassProbe(pair))
    \/ (\E op \in {"select", "rollback"} : PreparePointer(op))
    \/ CommitPointer(s.selection) \/ AbortStoreTxn \/ DropRollback
    \/ BeginLoad(s.pin["newHost"] = "none") \/ BindGeneration \/ LoadFails
    \/ (\E d \in Digests : Collect(d, d # s.selection, d # s.backup, ~Claimed(d))
                            \/ CommitGc(d))
    \/ (\E g \in Hosts : StopHost(g) \/ ManagedUnconfined(g)
           \/ (\E f \in InputKeys : ManagedLaunch(g, f, ExactReceipt(g), ProfileAllows(f), f \in Fields)
                                       \/ RejectEnabled(g, f) \/ NativeLaunchFails(g, f)))
    \/ (\E reason \in FallbackReasons, outcome \in {"refuse", "fallback"} :
            SettleFailedLaunch(reason, outcome, FALSE))
    \/ SweepOld \/ ForgetOld(~s.oldResources)
ProposedNext == (ProposedStep \/ UNCHANGED s) /\ UNCHANGED b

DigestVerified == s.installed \subseteq s.digestOK
OneJailGeneration == \A g \in Hosts : s.pin[g] = s.first[g]
ReceiptOnLaunch == s.launch # "bad-receipt"
RefuseUnsupported == s.launch # "unsupported"
RefuseUnknownKey == s.launch # "unknown-key"
NoUnconfinedFallback == s.launch # "fallback"
PointerPairCommitted == s.pointerCommitOK
SelectedKept == s.selection \in s.installed
RollbackKept == s.backup = "none" \/ s.backup \in s.installed
ClaimedKept == \A d \in Digests : Claimed(d) => d \in s.installed
OwnerRecordKept == s.oldResources => s.ownerRecord
====
