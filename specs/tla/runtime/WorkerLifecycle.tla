---- MODULE WorkerLifecycle ----
EXTENDS Naturals, GuestRuntimeIdentity

\* Assumptions: HostCallRPC owns reply and EOF behavior per TransportEpoch.
\* SandboxGrantEpoch owns the policy snapshot returned by launch-policy!.
\* ExtensionReload supplies host-owned canonical package paths.
\* JailArtifact owns the one JailGeneration for this gateway process.
CONSTANTS MaxWorkers, Profiles, CheckKeyLock, CheckRetirement, CheckPolicy,
          CheckSpareRole, CheckSpareDir, CheckProbe, CheckSweep, CheckNative,
          CheckTuple, CheckPins, CheckTempClose, CheckDemandPin
VARIABLES profile, procs, nextId, slot, demand, policy, retired, poolOn,
          keptDirs, selection, storedArtifacts, probe, bad, shutdown,
          stopKeys, keptChild
vars == <<profile, procs, nextId, slot, demand, policy, retired, poolOn,
          keptDirs, selection, storedArtifacts, probe, bad, shutdown,
          stopKeys, keptChild>>

WorkerIdentity == {"sandbox", "shared", "trustedA", "trustedB"}
WorkerGeneration == 1..MaxWorkers
JailGeneration == "gateway-jail"
Dirs == {"a", "b"}
Dir(k) == IF k = "trustedB" /\ profile # "same-dir" THEN "b" ELSE "a"
TrustedExtension(k) == k \in {"trustedA", "trustedB"}
Role(k) == IF TrustedExtension(k) THEN "extension" ELSE k
NoKey == "none"
Artifacts == {1, 2}
HandOffProfiles == {"handoff", "handoff-runtime", "handoff-protocol", "handoff-environment"}
HandOff == profile \in HandOffProfiles
SandboxProfile == profile \in {"core", "core-babashka"}
\* The session has a fixed pin. A new catalog does not change it.
RuntimeId(g) == IF profile = "core-babashka" \/ (g = 2 /\ profile = "handoff-runtime")
                THEN "babashka" ELSE "python"
ArtifactGeneration(g) == IF profile \in {"handoff", "core-babashka"} THEN g ELSE 1
ArtifactPin(g) == GuestPin(RuntimeId(g), ArtifactGeneration(g))
SessionPin == ArtifactPin(1)
Protocol(g) == IF profile = "handoff-protocol" THEN g ELSE 1
Environment(g, dir) == <<dir, IF profile = "handoff-environment" THEN g ELSE 1>>
Compatibility(g, role, dir) == <<ArtifactPin(g), GuestFormat(RuntimeId(g)), Protocol(g),
                                 role, Environment(g, dir), JailGeneration>>
Stage == {"unused", "spawn", "native-return", "connect", "bootstrap",
          "prewarm", "temp-close", "ready", "exited"}
Owners == {"none", "direct", "pool", "claim", "installed", "cleanup", "shutdown",
           "retire-diagnostic", "key-stop", "key-tree", "key-closed", "rejected-start", "signalled"}
Blank == [stage |-> "unused", owner |-> "none", key |-> NoKey, dir |-> "a",
          artifact |-> 1, spare |-> FALSE, pin |-> FALSE, open |-> FALSE, tempOpen |-> FALSE, callback |-> FALSE,
          join |-> FALSE, keep |-> FALSE]
Request == [stage |-> "idle", mode |-> "live", artifact |-> 1, missed |-> FALSE, pin |-> FALSE]
EmptyProbe == [stage |-> "idle", key |-> NoKey, pid |-> 0]
Flags == {"probe", "sweep", "handoff", "published-after-stop",
          "retired-start", "no-policy", "late-native", "probe-replacement"}
Stopping == {"running", "keys-sampled", "waiting", "deadline", "returned"}

Init == /\ profile \in Profiles
        /\ procs = [p \in WorkerGeneration |-> Blank]
        /\ nextId = 1
        /\ slot = [k \in WorkerIdentity |-> 0]
        /\ demand = [k \in WorkerIdentity |-> Request]
        /\ policy = "none"
        /\ retired = {}
        /\ poolOn = (HandOff \/ profile \in {"pool", "shared", "shutdown", "same-dir"})
        /\ keptDirs = IF poolOn THEN (IF profile = "pool" THEN Dirs ELSE {"a"}) ELSE {}
        /\ selection = 1
        /\ storedArtifacts = Artifacts
        /\ probe = EmptyProbe
        /\ bad = {}
        /\ shutdown = "running"
        /\ stopKeys = {}
        /\ keptChild = "none"

AllowedKey(k) == CASE SandboxProfile -> k = "sandbox"
                  [] profile = "shared" -> k = "shared"
                  [] profile \in {"pool", "same-dir"} -> TrustedExtension(k)
                  [] profile = "shutdown" -> k = "trustedA"
                  [] OTHER -> k \in {"trustedA", "shared"}
Alive(p) == IF p = 0 THEN FALSE ELSE procs[p].stage \in
              {"native-return", "connect", "bootstrap", "prewarm", "temp-close", "ready"}
Pool(d) == {p \in WorkerGeneration : procs[p].owner = "pool" /\ procs[p].dir = d}
KeyStop(p) == procs[p].owner \in {"retire-diagnostic", "key-stop", "key-tree", "key-closed"}
StopHeld(k) == \E p \in WorkerGeneration : KeyStop(p) /\ procs[p].key = k
RejectedStartHeld(k) == \E p \in WorkerGeneration : procs[p].owner = "rejected-start" /\ procs[p].key = k
Held(k) == demand[k].stage # "idle" \/ StopHeld(k) \/ RejectedStartHeld(k)
Warm(p) == procs[p].stage \in {"prewarm", "temp-close"}
CanWarm(p) == procs[p].owner \in {"pool", "claim", "direct", "cleanup", "shutdown", "none"}

\* worker.clj:451–461,1607–1613. These atom writes do not acquire the key lock.
RegisterPolicy == /\ SandboxProfile /\ policy = "none"
                  /\ policy' = "set"
                  /\ UNCHANGED <<profile, procs, nextId, slot, demand, retired, poolOn,
                                  keptDirs, selection, storedArtifacts, probe, bad, shutdown,
                                  stopKeys, keptChild>>
LiftRetirement == /\ SandboxProfile /\ policy = "set" /\ "sandbox" \in retired
                  /\ retired' = retired \ {"sandbox"}
                  /\ UNCHANGED <<profile, procs, nextId, slot, demand, policy, poolOn,
                                  keptDirs, selection, storedArtifacts, probe, bad, shutdown,
                                  stopKeys, keptChild>>
ForgetPolicy == /\ SandboxProfile /\ policy = "set" /\ slot["sandbox"] = 0
                /\ policy' = "none"
                /\ UNCHANGED <<profile, procs, nextId, slot, demand, retired, poolOn,
                                keptDirs, selection, storedArtifacts, probe, bad, shutdown,
                                stopKeys, keptChild>>
ForgetRetirement == /\ SandboxProfile /\ policy = "none" /\ "sandbox" \in retired
                    /\ retired' = retired \ {"sandbox"}
                    /\ UNCHANGED <<profile, procs, nextId, slot, demand, policy, poolOn,
                                    keptDirs, selection, storedArtifacts, probe, bad, shutdown,
                                    stopKeys, keptChild>>

\* worker.clj:306–327,1244–1275. Competing callers use the same key lock.
BeginStart(k, m) == /\ AllowedKey(k) /\ (~Held(k) \/ ~CheckKeyLock)
                   /\ (k \notin retired \/ ~CheckRetirement) /\ slot[k] = 0
                   /\ (nextId <= MaxWorkers \/ (TrustedExtension(k) /\ Pool(Dir(k)) # {}))
                   /\ (m = "live" \/ k = "shared")
                   /\ shutdown \in {"running", "returned"}
                   /\ demand' = [demand EXCEPT ![k] = [Request EXCEPT !.mode = m,
                                            !.stage = IF HandOff THEN "capture" ELSE "select"]]
                   /\ bad' = (IF k \in retired THEN bad \cup {"retired-start"} ELSE bad)
                   /\ UNCHANGED <<profile, procs, nextId, slot, policy, retired, poolOn,
                                   keptDirs, selection, storedArtifacts, probe, shutdown,
                                   stopKeys, keptChild>>
\* PROPOSAL: acquire the selection and its pin in one store operation, after key admission.
CaptureSelection(k) == /\ HandOff /\ demand[k].stage = "capture"
                       /\ selection \in storedArtifacts
                       /\ demand' = [demand EXCEPT ![k].stage = "select",
                                        ![k].artifact = selection, ![k].pin = TRUE]
                       /\ UNCHANGED <<profile, procs, nextId, slot, policy, retired, poolOn,
                                       keptDirs, selection, storedArtifacts, probe, bad, shutdown,
                                       stopKeys, keptChild>>
RejectDead(k) == /\ AllowedKey(k) /\ ~Held(k) /\ k \notin retired
                 /\ slot[k] # 0 /\ ~Alive(slot[k])
                 /\ retired' = retired \cup {k}
                 /\ UNCHANGED <<profile, procs, nextId, slot, demand, policy, poolOn,
                                 keptDirs, selection, storedArtifacts, probe, bad, shutdown,
                                 stopKeys, keptChild>>

\* worker.clj:334–343,1069–1085. Only record keys can take a spare.
\* PROPOSAL (handoff profile): compare the compatibility tuple at the claim.
CanTake(k,p) == /\ poolOn /\ (TrustedExtension(k) \/ ~CheckSpareRole)
                /\ procs[p].owner = "pool" /\ (procs[p].dir = Dir(k) \/ ~CheckSpareDir)
                /\ (~HandOff \/ ~CheckTuple \/
                    Compatibility(demand[k].artifact, Role(k), Dir(k)) =
                      Compatibility(procs[p].artifact, "extension", procs[p].dir))
Take(k,p) == /\ demand[k].stage = "select" /\ CanTake(k,p)
             /\ procs' = [procs EXCEPT ![p].owner = "claim", ![p].key = k]
             /\ demand' = [demand EXCEPT ![k].stage = "wait"]
             /\ bad' = (IF Compatibility(demand[k].artifact, Role(k), Dir(k)) =
                          Compatibility(procs[p].artifact, "extension", procs[p].dir)
                        THEN bad ELSE bad \cup {"handoff"})
             /\ UNCHANGED <<profile, nextId, slot, policy, retired, poolOn, keptDirs,
                             selection, storedArtifacts, probe, shutdown, stopKeys, keptChild>>
NoSpare(k) == /\ demand[k].stage = "select"
              /\ ~\E p \in WorkerGeneration : CanTake(k,p)
              /\ demand' = [demand EXCEPT ![k].stage = "fresh"]
              /\ UNCHANGED <<profile, procs, nextId, slot, policy, retired, poolOn,
                              keptDirs, selection, storedArtifacts, probe, bad, shutdown,
                              stopKeys, keptChild>>
Refill(d) == /\ poolOn /\ d \in keptDirs /\ Pool(d) = {} /\ nextId <= MaxWorkers
             /\ selection \in storedArtifacts
             /\ procs' = [procs EXCEPT ![nextId] = [Blank EXCEPT !.stage = "spawn",
                            !.owner = "pool", !.spare = TRUE, !.dir = d, !.artifact = selection, !.pin = TRUE]]
             /\ nextId' = nextId + 1
             /\ UNCHANGED <<profile, slot, demand, policy, retired, poolOn, keptDirs,
                             selection, storedArtifacts, probe, bad, shutdown, stopKeys, keptChild>>

\* worker.clj:856–887. Capture the policy before submitting the native spawn.
StartDirect(k) == /\ demand[k].stage = "fresh" /\ nextId <= MaxWorkers
                  /\ (k # "sandbox" \/ policy = "set" \/ ~CheckPolicy)
                  /\ demand[k].artifact \in storedArtifacts
                  /\ procs' = [procs EXCEPT ![nextId] = [Blank EXCEPT !.stage = "spawn",
                                  !.owner = "direct", !.key = k, !.dir = Dir(k),
                                  !.artifact = demand[k].artifact, !.pin = TRUE]]
                  /\ nextId' = nextId + 1
                  /\ demand' = [demand EXCEPT ![k].stage = "wait", ![k].pin = FALSE]
                  /\ bad' = (IF k = "sandbox" /\ policy # "set" THEN bad \cup {"no-policy"} ELSE bad)
                  /\ UNCHANGED <<profile, slot, policy, retired, poolOn, keptDirs,
                                  selection, storedArtifacts, probe, shutdown, stopKeys, keptChild>>
FailBeforeSpawn(k) == /\ demand[k].stage = "fresh"
                      /\ (nextId > MaxWorkers \/ (k = "sandbox" /\ policy = "none")
                          \/ demand[k].artifact \notin storedArtifacts)
                      /\ demand' = [demand EXCEPT ![k] = Request]
                      /\ UNCHANGED <<profile, procs, nextId, slot, policy, retired, poolOn,
                                      keptDirs, selection, storedArtifacts, probe, bad, shutdown,
                                      stopKeys, keptChild>>

\* worker.clj:576–603,877–895. A timeout does not cancel the native call.
NativeReturn(p) == /\ procs[p].stage = "spawn"
                   /\ procs' = [procs EXCEPT ![p].stage = "native-return"]
                   /\ UNCHANGED <<profile, nextId, slot, demand, policy, retired, poolOn,
                                   keptDirs, selection, storedArtifacts, probe, bad, shutdown,
                                   stopKeys, keptChild>>
Advance(p) == /\ LET x == procs[p] IN
                  CASE x.stage = "native-return" -> x.owner # "cleanup" \/ x.spare \/ ~CheckNative
                    [] x.stage = "connect" -> TRUE
                    [] x.stage = "bootstrap" -> x.open
                    [] Warm(p) -> CanWarm(p) /\ x.open
                    [] OTHER -> FALSE
              /\ LET x == procs[p]
                     step == CASE x.stage = "native-return" -> "connect"
                               [] x.stage = "connect" -> "bootstrap"
                               [] x.stage = "bootstrap" ->
                                  IF x.owner = "direct" /\ demand[x.key].mode = "live"
                                  THEN "ready" ELSE "prewarm"
                               [] x.stage = "prewarm" -> IF CheckTempClose THEN "temp-close" ELSE "ready"
                               [] OTHER -> "ready"
                 IN procs' = [procs EXCEPT ![p].stage = step,
                                 ![p].open = IF x.stage = "connect" THEN TRUE ELSE x.open,
                                 ![p].tempOpen = IF step = "prewarm" THEN TRUE
                                                 ELSE IF x.stage = "temp-close" THEN FALSE
                                                 ELSE x.tempOpen]
              /\ bad' = (IF procs[p].stage = "native-return" /\
                           procs[p].owner = "cleanup" /\ ~procs[p].spare
                        THEN bad \cup {"late-native"} ELSE bad)
              /\ UNCHANGED <<profile, nextId, slot, demand, policy, retired, poolOn,
                              keptDirs, selection, storedArtifacts, probe, shutdown,
                              stopKeys, keptChild>>

\* worker.clj:1050–1055,1059–1092,1273–1275. A taken spare may outlive its waiter.
\* Queue cleanup without interrupting the future. Take timeout falls back to fresh start.
AbandonStart(p, fallback) ==
    /\ LET x == procs[p] IN
         /\ x.owner \in {"claim", "direct"}
         /\ IF x.owner = "claim" THEN x.stage # "ready" \/ ~Alive(p)
            ELSE ~fallback /\ x.stage \in {"spawn", "native-return", "connect", "bootstrap",
                                         "prewarm", "temp-close", "exited"}
    /\ procs' = [procs EXCEPT ![p].owner = "cleanup"]
    /\ demand' = [demand EXCEPT ![procs[p].key] = IF fallback THEN [@ EXCEPT !.stage = "fresh"] ELSE Request]
    /\ UNCHANGED <<profile, nextId, slot, policy, retired, poolOn, keptDirs,
                    selection, storedArtifacts, probe, bad, shutdown, stopKeys, keptChild>>
FailSpare(p) == /\ procs[p].owner \in {"pool", "claim", "cleanup", "shutdown", "none"}
                /\ procs[p].stage \in {"spawn", "connect", "bootstrap", "prewarm", "temp-close"}
                /\ procs' = [procs EXCEPT ![p].stage = "exited", ![p].pin = FALSE,
                                          ![p].open = FALSE]
                /\ UNCHANGED <<profile, nextId, slot, demand, policy, retired, poolOn,
                                keptDirs, selection, storedArtifacts, probe, bad, shutdown,
                                stopKeys, keptChild>>

\* worker.clj:1227–1275. Publish runs before release of the key lock.
MatchesSessionPin(k,p) == k = "sandbox" => ArtifactPin(procs[p].artifact) = SessionPin
Publishable(k,p) == /\ procs[p].key = k /\ procs[p].owner \in {"direct", "claim"}
                    /\ MatchesSessionPin(k,p)
                    /\ demand[k].stage = "wait" /\ slot[k] = 0 /\ procs[p].stage = "ready"
StartCurrent(k) == shutdown \in {"running", "returned"} /\ ~demand[k].missed
Publish(k,p, current) == /\ Publishable(k,p) /\ current
                /\ procs' = [procs EXCEPT ![p].owner = "installed", ![p].callback = (k # "shared")]
                /\ slot' = [slot EXCEPT ![k] = p]
                /\ demand' = [demand EXCEPT ![k] = Request]
                /\ bad' = (IF ~StartCurrent(k)
                          THEN bad \cup {"published-after-stop"} ELSE bad)
                /\ UNCHANGED <<profile, nextId, policy, retired, poolOn, keptDirs,
                                selection, storedArtifacts, probe, shutdown, stopKeys, keptChild>>

\* worker.clj:1219-1232. Reject a result from a start before shutdown.
RejectOldStart(k,p) == /\ Publishable(k,p) /\ ~StartCurrent(k)
                       /\ procs' = [procs EXCEPT ![p].owner = "rejected-start"]
                       /\ demand' = [demand EXCEPT ![k] = Request]
                       /\ UNCHANGED <<profile, nextId, slot, policy, retired, poolOn, keptDirs,
                                       selection, storedArtifacts, probe, bad, shutdown, stopKeys, keptChild>>

\* worker.clj:1474–1485,1590–1600,1641–1654. Remove under the key lock.
\* Snapshot stop threads keep their join entry until the lock-held stop call returns.
BeginKeyStop(k, retire, keep, join) ==
    /\ AllowedKey(k) /\ ~Held(k) /\ slot[k] # 0
    /\ procs' = [procs EXCEPT ![slot[k]].owner = IF retire THEN "retire-diagnostic" ELSE "key-stop",
                             ![slot[k]].join = join, ![slot[k]].keep = keep]
    /\ slot' = (IF retire THEN slot ELSE [slot EXCEPT ![k] = 0])
    /\ retired' = (IF retire THEN retired \cup {k} ELSE retired)
    /\ UNCHANGED <<profile, nextId, demand, policy, poolOn, keptDirs,
                    selection, storedArtifacts, probe, bad, shutdown, stopKeys, keptChild>>

\* worker.clj:1594–1600,1479–1484. Retire marks first and keeps the slot during diagnostics.
EndRetireDiagnostic(p) ==
    /\ procs[p].owner = "retire-diagnostic"
    /\ slot' = [slot EXCEPT ![procs[p].key] = 0]
    /\ procs' = [procs EXCEPT ![p].owner = "key-stop"]
    /\ UNCHANGED <<profile, nextId, demand, policy, retired, poolOn, keptDirs,
                    selection, storedArtifacts, probe, bad, shutdown, stopKeys, keptChild>>

\* worker.clj:987–998. Take the tree before closing the peer.
CaptureStopTree(p) ==
    /\ procs[p].owner = "key-stop"
    /\ procs' = [procs EXCEPT ![p].owner = "key-tree", ![p].keep = @ /\ Alive(p)]
    /\ UNCHANGED <<profile, nextId, slot, demand, policy, retired, poolOn, keptDirs,
                    selection, storedArtifacts, probe, bad, shutdown, stopKeys, keptChild>>
CloseStoppedPeer(p) ==
    /\ procs[p].owner = "key-tree"
    /\ procs' = [procs EXCEPT ![p].owner = "key-closed", ![p].open = FALSE]
    /\ keptChild' = (IF procs[p].keep THEN "kept" ELSE keptChild)
    /\ UNCHANGED <<profile, nextId, slot, demand, policy, retired, poolOn, keptDirs,
                    selection, storedArtifacts, probe, bad, shutdown, stopKeys>>

\* worker.clj:999–1014,1484. Finish the stop attempt before releasing the key.
\* waitFor can also see exit before return; destroyForcibly need not wait for exit.
FinishKeyStop(p) ==
    /\ procs[p].owner = "key-closed"
    /\ procs' = [procs EXCEPT ![p].owner = IF Alive(p) THEN "signalled" ELSE "none",
                              ![p].join = FALSE, ![p].keep = FALSE]
    /\ stopKeys' = (IF procs[p].join THEN stopKeys \ {procs[p].key} ELSE stopKeys)
    /\ UNCHANGED <<profile, nextId, slot, demand, policy, retired, poolOn, keptDirs,
                    selection, storedArtifacts, probe, bad, shutdown, keptChild>>

\* worker.clj:569–574,978–1014,1087–1092. Separate the stop attempt from disposal.
Reap(p) == /\ procs[p].owner \in {"cleanup", "shutdown"}
           /\ (procs[p].stage \in {"ready", "exited"}
               \/ (procs[p].owner = "cleanup" /\ ~procs[p].spare /\
                   procs[p].stage \in {"native-return", "connect", "bootstrap", "prewarm", "temp-close"}))
           /\ procs' = [procs EXCEPT ![p].owner = "none", ![p].stage = "exited",
                                     ![p].open = FALSE, ![p].pin = FALSE]
           /\ UNCHANGED <<profile, nextId, slot, demand, policy, retired, poolOn,
                           keptDirs, selection, storedArtifacts, probe, bad, shutdown,
                           stopKeys, keptChild>>
\* worker.clj:998-1014,1227-1250. The socket is closed before return.
\* A forced signal need not have ended the process when the key is released.
FinishRejectedStart(p) ==
    /\ procs[p].owner = "rejected-start"
    /\ procs' = [procs EXCEPT ![p].owner = IF Alive(p) THEN "signalled" ELSE "none",
                              ![p].open = FALSE]
    /\ UNCHANGED <<profile, nextId, slot, demand, policy, retired, poolOn,
                    keptDirs, selection, storedArtifacts, probe, bad, shutdown,
                    stopKeys, keptChild>>
ProcessExit(p) == /\ (procs[p].owner \in {"installed", "signalled", "rejected-start"} \/ KeyStop(p) \/
                      (procs[p].owner \in {"pool", "claim"} /\ procs[p].stage = "ready"))
                  /\ Alive(p)
                  /\ procs' = [procs EXCEPT ![p].stage = "exited", ![p].open = FALSE,
                                ![p].pin = FALSE,
                                ![p].owner = IF @ = "signalled" THEN "none" ELSE @]
                  /\ UNCHANGED <<profile, nextId, slot, demand, policy, retired, poolOn,
                                  keptDirs, selection, storedArtifacts, probe, bad, shutdown,
                                  stopKeys, keptChild>>
PeerClose(p) == /\ procs[p].owner = "installed" /\ procs[p].open
                /\ procs' = [procs EXCEPT ![p].open = FALSE]
                /\ UNCHANGED <<profile, nextId, slot, demand, policy, retired, poolOn,
                                keptDirs, selection, storedArtifacts, probe, bad, shutdown,
                                stopKeys, keptChild>>

\* worker.clj:1233–1242. onExit may run after a replacement is published.
Sweep(p) == /\ procs[p].stage = "exited" /\ procs[p].callback
            /\ ~Held(procs[p].key)
            /\ (slot[procs[p].key] = p \/ ~CheckSweep)
            /\ procs' = [procs EXCEPT ![p].callback = FALSE]
            /\ bad' = (IF slot[procs[p].key] \notin {0,p} THEN bad \cup {"sweep"} ELSE bad)
            /\ UNCHANGED <<profile, nextId, slot, demand, policy, retired, poolOn, keptDirs,
                            selection, storedArtifacts, probe, shutdown, stopKeys, keptChild>>
SkipSweep(p) == /\ procs[p].stage = "exited" /\ procs[p].callback
                /\ ~Held(procs[p].key) /\ slot[procs[p].key] # p
                /\ procs' = [procs EXCEPT ![p].callback = FALSE]
                /\ UNCHANGED <<profile, nextId, slot, demand, policy, retired, poolOn, keptDirs,
                                selection, storedArtifacts, probe, bad, shutdown, stopKeys, keptChild>>

\* worker.clj:1147–1197. A reply can arrive before a stop and be checked after it.
StartProbe(k) == /\ probe.stage = "idle" /\ Alive(slot[k]) /\ k \notin retired
                 /\ probe' = [stage |-> "wait", key |-> k, pid |-> slot[k]]
                 /\ UNCHANGED <<profile, procs, nextId, slot, demand, policy, retired, poolOn,
                                 keptDirs, selection, storedArtifacts, bad, shutdown, stopKeys, keptChild>>
ProbeReply == /\ probe.stage = "wait" /\ procs[probe.pid].open
              /\ probe' = [probe EXCEPT !.stage = "reply"]
              /\ UNCHANGED <<profile, procs, nextId, slot, demand, policy, retired, poolOn,
                              keptDirs, selection, storedArtifacts, bad, shutdown, stopKeys, keptChild>>
ProbeFinish == /\ probe.stage \in {"wait", "reply"}
               /\ LET same == probe.pid = slot[probe.key]
                      ok == probe.stage = "reply" /\ (same \/ ~CheckProbe)
                  IN /\ probe' = [probe EXCEPT !.stage = IF ok THEN "ok" ELSE "failed"]
                     /\ bad' = (IF ok /\ ~same
                                THEN bad \cup (IF slot[probe.key] = 0 THEN {"probe"}
                                               ELSE {"probe", "probe-replacement"})
                                ELSE bad)
               /\ UNCHANGED <<profile, procs, nextId, slot, demand, policy, retired, poolOn,
                               keptDirs, selection, storedArtifacts, shutdown, stopKeys, keptChild>>

\* worker.clj:1077–1109. Prune and take both detach entries under the spares lock.
Prune(d) == /\ d \in keptDirs
            /\ keptDirs' = keptDirs \ {d}
            /\ procs' = [p \in WorkerGeneration |-> IF p \in Pool(d)
                         THEN [procs[p] EXCEPT !.owner = "cleanup"] ELSE procs[p]]
            /\ UNCHANGED <<profile, nextId, slot, demand, policy, retired, poolOn,
                            selection, storedArtifacts, probe, bad, shutdown, stopKeys, keptChild>>

\* PROPOSAL: activation can change the next request, not the live worker or jail.
Activate == /\ (HandOff \/ profile = "core-babashka") /\ selection = 1
            /\ selection' = 2
            /\ UNCHANGED <<profile, procs, nextId, slot, demand, policy, retired, poolOn,
                            keptDirs, storedArtifacts, probe, bad, shutdown, stopKeys, keptChild>>
Collect == /\ HandOff /\ selection = 2 /\ 1 \in storedArtifacts
           /\ (~CheckPins \/ ~\E p \in WorkerGeneration : procs[p].artifact = 1 /\ procs[p].pin)
           /\ (~CheckDemandPin \/ ~\E k \in WorkerIdentity : demand[k].artifact = 1 /\ demand[k].pin)
           /\ storedArtifacts' = storedArtifacts \ {1}
           /\ UNCHANGED <<profile, procs, nextId, slot, demand, policy, retired, poolOn,
                           keptDirs, selection, probe, bad, shutdown, stopKeys, keptChild>>

\* worker.clj:1670-1674. Freeze starts and take the key snapshot together.
SnapshotKeys == /\ profile = "shutdown" /\ shutdown = "running"
                /\ shutdown' = "keys-sampled"
                /\ stopKeys' = {k \in WorkerIdentity : slot[k] # 0}
                /\ demand' = [k \in WorkerIdentity |-> IF demand[k].stage # "idle"
                              THEN [demand[k] EXCEPT !.missed = TRUE] ELSE demand[k]]
                /\ UNCHANGED <<profile, procs, nextId, slot, policy, retired,
                                poolOn, keptDirs, selection, storedArtifacts, probe, bad, keptChild>>
\* worker.clj:1631-1636. Transfer ownership of the detached spare futures.
DrainPool == /\ shutdown = "keys-sampled"
             /\ shutdown' = "waiting" /\ poolOn' = FALSE
             /\ procs' = [p \in WorkerGeneration |-> IF procs[p].owner = "pool"
                          THEN [procs[p] EXCEPT !.owner = "shutdown"] ELSE procs[p]]
             /\ UNCHANGED <<profile, nextId, slot, demand, policy, retired, keptDirs,
                             selection, storedArtifacts, probe, bad, stopKeys, keptChild>>
SnapshotStopPending(k) ==
    shutdown \in {"waiting", "deadline", "returned"} /\ k \in stopKeys
StopSnapshotKey(k) ==
    /\ SnapshotStopPending(k)
    /\ BeginKeyStop(k, FALSE, FALSE, TRUE)
SnapshotKeyGone(k) ==
    /\ SnapshotStopPending(k) /\ ~Held(k) /\ slot[k] = 0
    /\ stopKeys' = stopKeys \ {k}
    /\ UNCHANGED <<profile, procs, nextId, slot, demand, policy, retired, poolOn,
                    keptDirs, selection, storedArtifacts, probe, bad, shutdown, keptChild>>

\* worker.clj:1645–1649. Model the dropped owner only when the guard is absent.
SpareStopTimeout(p, keepOwner) == /\ ~keepOwner
                       /\ shutdown \in {"deadline", "returned"}
                       /\ procs[p].owner = "shutdown" /\ procs[p].stage \notin {"ready", "exited"}
                       /\ procs' = [procs EXCEPT ![p].owner = "none"]
                       /\ UNCHANGED <<profile, nextId, slot, demand, policy, retired,
                                       poolOn, keptDirs, selection, storedArtifacts, probe, bad,
                                       shutdown, stopKeys, keptChild>>
\* worker.clj:1652–1654. Join deadline does not cancel stop threads.
StopDeadline == /\ shutdown = "waiting" /\ shutdown' = "deadline"
                /\ UNCHANGED <<profile, procs, nextId, slot, demand, policy, retired,
                                poolOn, keptDirs, selection, storedArtifacts, probe, bad,
                                stopKeys, keptChild>>
ReturnStop == /\ (shutdown = "deadline" \/
                  (shutdown = "waiting" /\ stopKeys = {} /\
                   ~\E p \in WorkerGeneration : procs[p].owner = "shutdown"))
              /\ shutdown' = "returned" /\ policy' = "none" /\ retired' = {}
              /\ keptChild' = (IF keptChild = "kept" THEN "stop-attempted" ELSE keptChild)
              /\ UNCHANGED <<profile, procs, nextId, slot, demand, poolOn, keptDirs,
                              selection, storedArtifacts, probe, bad, stopKeys>>

\* An idle gateway or a non-responding native operation can wait indefinitely.
Idle == UNCHANGED vars
Next == \/ Idle \/ RegisterPolicy \/ LiftRetirement \/ ForgetPolicy \/ ForgetRetirement
        \/ \E k \in WorkerIdentity :
              \/ CaptureSelection(k) \/ RejectDead(k) \/ NoSpare(k) \/ StartDirect(k) \/ FailBeforeSpawn(k)
              \/ StartProbe(k) \/ StopSnapshotKey(k) \/ SnapshotKeyGone(k)
              \/ (\E m \in {"live", "prestart"} : BeginStart(k,m))
              \/ (\E r, c \in BOOLEAN : BeginKeyStop(k,r,c,FALSE))
              \/ (\E p \in WorkerGeneration : Take(k,p) \/ Publish(k,p,StartCurrent(k)) \/ RejectOldStart(k,p))
        \/ \E d \in Dirs : Refill(d) \/ Prune(d)
        \/ \E p \in WorkerGeneration :
              \/ NativeReturn(p) \/ Advance(p) \/ Reap(p) \/ FinishRejectedStart(p) \/ ProcessExit(p) \/ PeerClose(p)
              \/ Sweep(p) \/ SkipSweep(p) \/ FailSpare(p) \/ SpareStopTimeout(p, TRUE)
              \/ EndRetireDiagnostic(p) \/ CaptureStopTree(p) \/ CloseStoppedPeer(p) \/ FinishKeyStop(p)
              \/ (\E f \in BOOLEAN : AbandonStart(p,f))
        \/ ProbeReply \/ ProbeFinish \/ Activate \/ Collect \/ DrainPool \/ SnapshotKeys
        \/ StopDeadline \/ ReturnStop

TypeOK == /\ profile \in ({"core", "core-babashka", "shared", "pool", "shutdown", "same-dir"} \cup HandOffProfiles)
          /\ procs \in [WorkerGeneration -> [stage : Stage, owner : Owners,
                         key : WorkerIdentity \cup {NoKey}, dir : Dirs, artifact : Artifacts,
                         spare : BOOLEAN, pin : BOOLEAN, open : BOOLEAN, tempOpen : BOOLEAN, callback : BOOLEAN,
                         join : BOOLEAN, keep : BOOLEAN]]
          /\ nextId \in 1..(MaxWorkers+1)
          /\ slot \in [WorkerIdentity -> 0..MaxWorkers]
          /\ demand \in [WorkerIdentity -> [stage : {"idle", "capture", "select", "fresh", "wait"},
                          mode : {"live", "prestart"}, artifact : Artifacts, missed : BOOLEAN, pin : BOOLEAN]]
          /\ policy \in {"none", "set"} /\ retired \subseteq WorkerIdentity
          /\ poolOn \in BOOLEAN /\ keptDirs \subseteq Dirs /\ selection \in Artifacts
          /\ storedArtifacts \subseteq Artifacts
          /\ probe \in [stage : {"idle", "wait", "reply", "ok", "failed"},
                        key : WorkerIdentity \cup {NoKey}, pid : 0..MaxWorkers]
          /\ bad \subseteq Flags /\ shutdown \in Stopping /\ stopKeys \subseteq WorkerIdentity
          /\ keptChild \in {"none", "kept", "stop-attempted"}
UniqueOwner == /\ \A k \in WorkerIdentity : slot[k] # 0 =>
                     procs[slot[k]].owner \in {"installed", "retire-diagnostic"} /\ procs[slot[k]].key = k
               /\ \A p \in WorkerGeneration : procs[p].owner \in {"installed", "retire-diagnostic"} =>
                     procs[p].key \in WorkerIdentity /\ slot[procs[p].key] = p
               /\ \A d \in Dirs : \A a,b \in Pool(d) : a = b
               /\ \A k \in WorkerIdentity :
                   \A a,b \in {p \in WorkerGeneration : procs[p].key = k /\
                                  procs[p].owner \in {"direct", "claim"}} : a = b
               /\ \A k \in WorkerIdentity : StopHeld(k) => demand[k].stage = "idle"
RetiredCannotStart == "retired-start" \notin bad
SandboxNeedsPolicy == "no-policy" \notin bad
SandboxUsesSessionPin == slot["sandbox"] # 0 => MatchesSessionPin("sandbox", slot["sandbox"])
LateNativeNeverConnects == "late-native" \notin bad
ProbeIsCurrent == "probe" \notin bad
ProbeRejectsReplacement == "probe-replacement" \notin bad
SweepIsCurrent == "sweep" \notin bad
CompatibleHandOff == "handoff" \notin bad
PinsProtectArtifacts == \A p \in WorkerGeneration : procs[p].pin =>
                          procs[p].artifact \in storedArtifacts
DemandPinProtectsSelection == \A k \in WorkerIdentity : demand[k].pin =>
                                demand[k].artifact \in storedArtifacts
LateSpareHasOwner == \A p \in WorkerGeneration : procs[p].stage = "ready" => procs[p].owner # "none"
NoStartDuringRejectedTeardown == \A k \in WorkerIdentity : RejectedStartHeld(k) => demand[k].stage = "idle"
NoPublishAfterStop == "published-after-stop" \notin bad
ReadyHasClosedWarmup == \A p \in WorkerGeneration : procs[p].stage = "ready" => ~procs[p].tempOpen

\* Do not require the OS, a blocked write, or guest warm-up to make progress.
StopSpec == Init /\ [][Next]_vars /\ WF_vars(SnapshotKeys) /\ WF_vars(DrainPool)
                 /\ WF_vars(StopDeadline) /\ WF_vars(ReturnStop)
ShutdownSettles == (shutdown # "running") ~> (shutdown = "returned")
====
