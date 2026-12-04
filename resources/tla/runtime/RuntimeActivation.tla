---- MODULE RuntimeActivation ----
EXTENDS FiniteSets, GuestRuntimeIdentity
CONSTANTS RuntimeIds, Installers, Hosts
DefaultGuests == {DefaultGuest}
VARIABLES b, a
vars == <<b, a>>

\* bin/vis-agent:121-128,149-156,1288-1330,1376-1387. The writer stages and
\* validates a release before renaming the selection and rollback record.
Record(selected, rollback) == [selected |-> selected, rollback |-> rollback]
BundleInit == /\ a = "unused"
              /\ b = [pc |-> "old", staged |-> "none", record |-> Record("old", "none"),
                        read |-> Record("none", "none")]
StageBundle(kind) == /\ b.pc = "old" /\ b' = [b EXCEPT !.pc = "ready", !.staged = kind]
CommitBundle(complete, atomic) ==
    /\ b.pc = "ready" /\ complete
    /\ b' = [b EXCEPT !.pc = "committed",
                      !.record = IF atomic THEN Record("new", b.record.selected)
                                  ELSE [b.record EXCEPT !.selected = "new"]]
RejectBundle == /\ b.pc = "ready" /\ b.staged = "incomplete"
                /\ b' = [b EXCEPT !.pc = "rejected"]
CaptureBundle == /\ b.read.selected = "none" /\ b' = [b EXCEPT !.read = b.record]
StopUpdate == /\ b.pc \in {"ready", "committed"}
              /\ b' = [b EXCEPT !.pc = "stopped"]
BundleNext == ((\E k \in {"complete", "incomplete"} : StageBundle(k)) \/
               CommitBundle(b.staged = "complete", TRUE) \/ RejectBundle \/ CaptureBundle \/
               StopUpdate \/ UNCHANGED b) /\ UNCHANGED a
BundleRecords == {Record("old", "none"), Record("new", "old")}
BundleTypeOK == /\ b.pc \in {"old", "ready", "committed", "rejected", "stopped"}
                /\ b.staged \in {"none", "complete", "incomplete"}
                /\ {b.record.selected, b.read.selected} \subseteq {"none", "old", "new"}
                /\ {b.record.rollback, b.read.rollback} \subseteq {"none", "old", "new"}
BundleSurvivesInterrupt == b.pc = "stopped" => b.record \in BundleRecords
ReaderSeesWholeSelection == b.read.selected # "none" => b.read \in BundleRecords
OnlyCompleteBundleSelected == b.record.selected = "new" => b.staged = "complete"

\* One aged runtime cache tree that the sweeper may consider.
CacheInit == /\ a = "unused"
             /\ b = [mode |-> "cache", reader |-> "idle", claimed |-> FALSE,
                       tree |-> TRUE, judged |-> FALSE]
ReaderHoldsStore == b.reader \in {"resolved", "claim-done"}
\* python/runtime.clj:169-188; paths.clj:465-509,518-535. The store lock
\* covers resolution and the required claim, not the public return.
\* A failed claim returns no path. After a successful claim, the sweeper
\* cannot remove this tree, so the model can release the lock at return.
ResolveLibrary(sharedLock) == /\ b.tree /\ b.reader = "idle" /\ sharedLock
                             /\ b' = [b EXCEPT !.reader = "resolved"]
ClaimLibrary(ok, required) == /\ b.reader = "resolved"
                             /\ b' = [b EXCEPT !.reader = IF (ok /\ b.tree) \/ ~required
                                                        THEN "claim-done" ELSE "refused",
                                               !.claimed = ok /\ b.tree]
ReturnLibrary == /\ b.reader = "claim-done"
                /\ b' = [b EXCEPT !.reader = IF b.tree THEN "returned" ELSE "missing"]
\* foundation/housekeeping.clj:372-411,695-717. Judgment holds the store
\* lock through removal. A live process claim is not eligible.
JudgeLibrary(sharedLock) == /\ b.tree /\ ~b.judged /\ ~b.claimed /\ sharedLock
                           /\ b' = [b EXCEPT !.judged = TRUE]
RemoveLibrary == /\ b.tree /\ b.judged /\ b' = [b EXCEPT !.tree = FALSE]
CacheNext == (ResolveLibrary(~b.judged) \/ (\E ok \in BOOLEAN : ClaimLibrary(ok, TRUE)) \/ ReturnLibrary
             \/ JudgeLibrary(~ReaderHoldsStore) \/ RemoveLibrary \/ UNCHANGED b) /\ UNCHANGED a
CacheTypeOK == /\ b.mode = "cache"
               /\ b.reader \in {"idle", "resolved", "claim-done", "returned", "missing", "refused"}
               /\ {b.claimed, b.judged, b.tree} \subseteq BOOLEAN
CacheKeepsClaims == b.claimed => b.tree
CacheReturnExists == /\ b.reader # "missing"
                     /\ b.reader = "returned" => b.claimed /\ b.tree

\* PROPOSAL: validated immutable artifacts, selection for the next process,
\* and claims that stay through load, service and known death until recovery.
NoneRef == <<"none", "none">>
Digests == RuntimeIds \X {"v1", "v2"}
Refs == Digests \cup {NoneRef}
GuestARevision1 == GuestPin(GuestA, "v1")
IntentSteps == {"idle", "downloaded", "checked", "published", "success", "failure"}
HostSteps == {"off", "loading", "serving", "dead", "reaped"}
NoIntent == [pc |-> "idle", target |-> NoneRef, valid |-> FALSE]
ProposalInit ==
    /\ b = "unused"
    /\ a = [store |-> {GuestARevision1}, verified |-> {GuestARevision1},
             selected |-> [r \in RuntimeIds |-> IF r = GuestA THEN GuestARevision1 ELSE NoneRef],
             backup |-> [r \in RuntimeIds |-> NoneRef],
             intents |-> [i \in Installers |-> NoIntent],
             host |-> [h \in Hosts |-> IF h = "old" THEN "serving" ELSE "off"],
             pin |-> [h \in Hosts |-> IF h = "old" THEN GuestARevision1 ELSE NoneRef],
             first |-> [h \in Hosts |-> IF h = "old" THEN GuestARevision1 ELSE NoneRef],
             gc |-> NoneRef]
ProposalTypeOK ==
    /\ a.store \subseteq Digests /\ a.verified \subseteq Digests
    /\ a.selected \in [RuntimeIds -> Refs] /\ a.backup \in [RuntimeIds -> Refs]
    /\ a.intents \in [Installers -> [pc: IntentSteps, target: Refs, valid: BOOLEAN]]
    /\ a.host \in [Hosts -> HostSteps] /\ a.pin \in [Hosts -> Refs]
    /\ a.first \in [Hosts -> Refs] /\ a.gc \in Refs

\* Download/verify are private to each installer. Valid stands for an exact
\* digest, trusted source, platform and protocol check of the staged artifact.
Download(i, d, valid) ==
    /\ a.intents[i].pc = "idle"
    /\ a' = [a EXCEPT !.intents[i] = [pc |-> "downloaded", target |-> d, valid |-> valid]]
Verify(i) ==
    /\ a.intents[i].pc = "downloaded"
    /\ a' = [a EXCEPT !.intents[i].pc = IF a.intents[i].valid THEN "checked" ELSE "failure"]
Publish(i, checked) ==
    LET d == a.intents[i].target IN
    /\ a.gc = NoneRef /\ a.intents[i].pc \in {"checked", "downloaded"} /\ checked
    /\ a' = [a EXCEPT !.store = @ \cup {d}, !.intents[i].pc = "published",
                      !.verified = IF a.intents[i].pc = "checked" THEN @ \cup {d} ELSE @]

\* A pointer commit changes the next process only. The same store lock fences
\* this commit and GC. Abort or crash before commit changes no pointers.
Select(i) ==
    LET d == a.intents[i].target r == d[1] IN
    /\ a.gc = NoneRef /\ a.intents[i].pc = "published" /\ d \in a.store
    /\ a' = [a EXCEPT !.selected[r] = d,
                      !.backup[r] = IF d = a.selected[r] THEN @ ELSE a.selected[r],
                      !.intents[i].pc = "success"]
Fail(i) ==
    /\ a.intents[i].pc \in {"downloaded", "checked", "published"}
    /\ a' = [a EXCEPT !.intents[i].pc = "failure"]
Rollback(r) ==
    /\ a.gc = NoneRef /\ a.backup[r] # NoneRef /\ a.backup[r] \in a.store
    /\ a' = [a EXCEPT !.selected[r] = a.backup[r], !.backup[r] = a.selected[r]]
Uninstall(r) ==
    /\ a.gc = NoneRef /\ a.selected[r] # NoneRef
    /\ a' = [a EXCEPT !.selected[r] = NoneRef, !.backup[r] = a.selected[r]]
ForgetRollback(r) ==
    /\ a.gc = NoneRef /\ a.backup[r] # NoneRef
    /\ a' = [a EXCEPT !.backup[r] = NoneRef]

\* Acquisition reads the current selection and holds a claim in ONE store
\* transaction. Library load runs later and neither changes nor drops the pin.
BeginBoot(h, r, fresh) ==
    LET d == a.selected[r] IN
    /\ a.gc = NoneRef /\ a.host[h] \in {"off", "serving"} /\ fresh /\ d \in a.store
    /\ a' = [a EXCEPT !.host[h] = "loading", !.pin[h] = d,
                      !.first[h] = IF @ = NoneRef THEN d ELSE @]
FinishBoot(h) ==
    /\ a.host[h] = "loading"
    /\ a' = [a EXCEPT !.host[h] = "serving"]
\* Load failure or process death ends this incarnation. A held claim survives
\* until recovery can prove that this owner incarnation is no longer alive.
StopHost(h) ==
    /\ a.host[h] \in {"loading", "serving"}
    /\ a' = [a EXCEPT !.host[h] = "dead"]
RecoverClaim(h, dead) ==
    /\ a.pin[h] # NoneRef /\ dead
    /\ a' = [a EXCEPT !.pin[h] = NoneRef, !.host[h] = IF @ = "dead" THEN "reaped" ELSE @]

Selected(d) == \E r \in RuntimeIds : a.selected[r] = d
Backup(d) == \E r \in RuntimeIds : a.backup[r] = d
Claimed(d) == \E h \in Hosts : a.pin[h] = d
Prepared(d) == \E i \in Installers : a.intents[i].target = d /\ a.intents[i].pc = "published"
JudgeGc(d, unselected, noBackup, unclaimed, unprepared) ==
    /\ a.gc = NoneRef /\ d \in a.store
    /\ unselected /\ noBackup /\ unclaimed /\ unprepared
    /\ a' = [a EXCEPT !.gc = d]
FinishGc ==
    /\ a.gc # NoneRef
    /\ a' = [a EXCEPT !.store = @ \ {a.gc}, !.verified = @ \ {a.gc}, !.gc = NoneRef]
AbortGc == /\ a.gc # NoneRef /\ a' = [a EXCEPT !.gc = NoneRef]

ProposalStep ==
    \/ (\E i \in Installers : Verify(i) \/ Publish(i, a.intents[i].pc = "checked") \/ Select(i) \/ Fail(i)
          \/ (\E d \in Digests, valid \in BOOLEAN : Download(i, d, valid)))
    \/ (\E r \in RuntimeIds : Rollback(r) \/ Uninstall(r) \/ ForgetRollback(r))
    \/ (\E h \in Hosts : FinishBoot(h) \/ StopHost(h) \/ RecoverClaim(h, a.host[h] = "dead")
          \/ (\E r \in RuntimeIds : BeginBoot(h, r, a.host[h] = "off")))
    \/ (\E d \in Digests : JudgeGc(d, ~Selected(d), ~Backup(d), ~Claimed(d), ~Prepared(d)))
    \/ FinishGc \/ AbortGc
ProposalNext == (ProposalStep \/ UNCHANGED a) /\ UNCHANGED b
RecoverDead(h) == RecoverClaim(h, a.host[h] = "dead") /\ UNCHANGED b
Settle(i) == (Select(i) \/ Fail(i)) /\ UNCHANGED b
ProposalSpec == /\ ProposalInit /\ [][ProposalNext]_vars
                /\ \A i \in Installers : WF_vars(Settle(i))
                /\ \A h \in Hosts : WF_vars(RecoverDead(h))
IntentSettles == \A i \in Installers :
    (a.intents[i].pc \in {"checked", "published"}) ~> (a.intents[i].pc \in {"success", "failure"})
ClaimsRecover == \A h \in Hosts : (a.host[h] = "dead") ~> (a.host[h] = "reaped")
VerifiedStore == a.store \subseteq a.verified
SelectionKept == \A r \in RuntimeIds :
    a.selected[r] # NoneRef => a.selected[r] \in a.store /\ a.selected[r][1] = r
RollbackKept == \A r \in RuntimeIds :
    a.backup[r] # NoneRef => a.backup[r] \in a.store /\ a.backup[r][1] = r
ClaimsKept == \A h \in Hosts : a.pin[h] # NoneRef => a.pin[h] \in a.store
IntentKept == \A d \in Digests : Prepared(d) => d \in a.store
OneBinding == \A h \in Hosts : a.pin[h] # NoneRef => a.pin[h] = a.first[h]
LiveClaim == \A h \in Hosts : a.host[h] \in {"loading", "serving"} => a.pin[h] # NoneRef


\* PROPOSAL integration slice. One published manifest ties the native engine,
\* build stamp, sidecar, launcher, jail and all guest runtime refs together.
\* RuntimeActivation's artifact-store slice owns per-intent verification and
\* recovery. This slice checks what a release commit must hold atomically.
Releases == {"old", "new"}
BundleKinds == {"engine", "stamp", "sidecar", "launcher", "jail"}
GuestKinds(g) == IF g = "old" THEN {GuestA} ELSE GuestIds
ReleaseFiles(g) == (BundleKinds \cup GuestKinds(g)) \X {g}
AllReleaseFiles == UNION {ReleaseFiles(g) : g \in Releases}
NoRelease == [generation |-> "none", files |-> {}]
Release(g) == [generation |-> g, files |-> ReleaseFiles(g)]
ReleaseRefs == {NoRelease} \cup
    [generation: Releases, files: SUBSET AllReleaseFiles]
ReleaseHosts == {"old-host", "new-host"}
ReleaseInit ==
    /\ b = "unused"
    /\ a = [selection |-> Release("old"), backup |-> NoRelease, pending |-> NoRelease,
             stage |-> "idle", files |-> ReleaseFiles("old"), used |-> {"old-host"},
             pin |-> [h \in ReleaseHosts |-> IF h = "old-host" THEN Release("old") ELSE NoRelease]]
ReleaseTypeOK ==
    /\ {a.selection, a.backup, a.pending} \subseteq ReleaseRefs
    /\ a.files \subseteq AllReleaseFiles /\ a.used \subseteq ReleaseHosts
    /\ a.stage \in {"idle", "verified", "rejected", "published", "done"}
    /\ a.pin \in [ReleaseHosts -> ReleaseRefs]
CheckRelease(ok) == /\ a.stage = "idle"
                    /\ a' = [a EXCEPT !.stage = IF ok THEN "verified" ELSE "rejected"]
PublishRelease ==
    /\ a.stage = "verified"
    /\ a' = [a EXCEPT !.files = @ \cup ReleaseFiles("new"), !.pending = Release("new"),
                      !.stage = "published"]
\* One commit also keeps the old manifest for rollback. Simulate a partial
\* pointer change by keeping the old stamp in the new manifest.
CommitRelease(whole) ==
    /\ a.stage = "published"
    /\ a' = [a EXCEPT !.selection = IF whole THEN a.pending ELSE
                                 [a.pending EXCEPT !.files = (@ \ {<<"stamp", "new">>}) \cup {<<"stamp", "old">>}],
                      !.backup = a.selection, !.pending = NoRelease, !.stage = "done"]
StopRelease == /\ a.stage \in {"verified", "rejected", "published"}
               /\ a' = [a EXCEPT !.stage = "done", !.pending = NoRelease]
RollbackRelease == /\ a.backup # NoRelease
                   /\ a' = [a EXCEPT !.selection = a.backup, !.backup = a.selection]
DropReleaseBackup == /\ a.backup # NoRelease /\ a' = [a EXCEPT !.backup = NoRelease]
\* One claim captures every ref in the boot catalog, before any use.
ClaimRelease(h, wholeCatalog) ==
    LET m == a.selection IN
    /\ h \notin a.used
    /\ a' = [a EXCEPT !.used = @ \cup {h},
                      !.pin[h] = IF wholeCatalog THEN m ELSE
                                    [m EXCEPT !.files = @ \ {GuestPin(GuestB, m.generation)}]]
ReleaseHostStops(h) == /\ a.pin[h] # NoRelease
                       /\ a' = [a EXCEPT !.pin[h] = NoRelease]
ReleasePinned(f) == \E h \in ReleaseHosts : f \in a.pin[h].files
CollectFile(f, unpinned) ==
    /\ f \in a.files /\ f \notin (a.selection.files \cup a.backup.files \cup a.pending.files)
    /\ unpinned
    /\ a' = [a EXCEPT !.files = @ \ {f}]
ReleaseStep ==
    \/ (\E ok \in BOOLEAN : CheckRelease(ok)) \/ PublishRelease \/ CommitRelease(TRUE) \/ StopRelease
    \/ RollbackRelease \/ DropReleaseBackup
    \/ (\E h \in ReleaseHosts : ClaimRelease(h, TRUE) \/ ReleaseHostStops(h))
    \/ (\E f \in AllReleaseFiles : CollectFile(f, ~ReleasePinned(f)))
ReleaseNext == (ReleaseStep \/ UNCHANGED a) /\ UNCHANGED b
CompleteRelease(m) == IF m = NoRelease THEN TRUE ELSE m = Release(m.generation)
SelectedReleaseWhole == \A m \in {a.selection, a.backup, a.pending} :
    CompleteRelease(m) /\ m.files \subseteq a.files
BootCatalogWhole == \A h \in ReleaseHosts : CompleteRelease(a.pin[h])
BootCatalogKept == \A h \in ReleaseHosts : a.pin[h].files \subseteq a.files
====
