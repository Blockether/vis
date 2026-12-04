---- MODULE GatewayDiscovery ----
EXTENDS Naturals, FiniteSets
CONSTANTS ChildOutlivesWait, HoldBootOwner

\* One registry key. IDs 1 and 2 are the possible detached children.
\* ID 3 is the old daemon. A stop releases its listener before deregistration.
Clients == {1, 2}
Old == 3
DaemonIds == Clients \cup {Old}
NoDaemon == 0

VARIABLES phase, pidAlive, listener, registry, oldPhase, launchOverLive
vars == <<phase, pidAlive, listener, registry, oldPhase, launchOverLive>>

Init ==
    /\ phase = [c \in Clients |-> "read"]
    /\ launchOverLive = FALSE
    /\ \/ /\ oldPhase = "none"
          /\ pidAlive = {}
          /\ listener = NoDaemon
          /\ registry = NoDaemon
       \/ /\ oldPhase = "serving"
          /\ pidAlive = {Old}
          /\ listener = Old
          /\ registry = Old

FirstRead(c) ==
    /\ phase[c] = "read"
    /\ phase' = [phase EXCEPT ![c] =
          IF registry \in pidAlive /\ registry = listener THEN "done" ELSE "miss"]
    /\ UNCHANGED <<pidAlive, listener, registry, oldPhase, launchOverLive>>

Claimed == {c \in Clients : phase[c] \in {"recheck", "launch", "boot", "registered", "wait"}}
Booting == {c \in Clients : phase[c] \in {"boot", "bootAfterWait"}}

Claim(c) ==
    /\ phase[c] = "miss"
    /\ Claimed = {}
    /\ phase' = [phase EXCEPT ![c] = "recheck"]
    /\ UNCHANGED <<pidAlive, listener, registry, oldPhase, launchOverLive>>

AttachOrWait(c) ==
    /\ phase[c] = "recheck"
    /\ registry \in pidAlive \/ (HoldBootOwner /\ Booting # {})
    /\ phase' = [phase EXCEPT ![c] = IF registry \in pidAlive /\ registry = listener THEN "done" ELSE "wait"]
    /\ UNCHANGED <<pidAlive, listener, registry, oldPhase, launchOverLive>>

SelectLaunch(c) ==
    /\ phase[c] = "recheck"
    /\ registry \notin pidAlive
    /\ (~HoldBootOwner \/ Booting = {})
    /\ phase' = [phase EXCEPT ![c] = "launch"]
    /\ UNCHANGED <<pidAlive, listener, registry, oldPhase, launchOverLive>>

RecoveryDone(c) ==
    /\ phase[c] = "wait"
    /\ phase' = [phase EXCEPT ![c] = "done"]
    /\ UNCHANGED <<pidAlive, listener, registry, oldPhase, launchOverLive>>

Launch(c) ==
    /\ phase[c] = "launch"
    /\ phase' = [phase EXCEPT ![c] = "boot"]
    /\ pidAlive' = pidAlive \cup {c}
    /\ launchOverLive' = (launchOverLive \/ registry \in pidAlive)
    /\ UNCHANGED <<listener, registry, oldPhase>>

WaitExpires(c) ==
    /\ ChildOutlivesWait
    /\ phase[c] = "boot"
    /\ phase' = [phase EXCEPT ![c] = "bootAfterWait"]
    /\ UNCHANGED <<pidAlive, listener, registry, oldPhase, launchOverLive>>

Register(c) ==
    /\ phase[c] \in {"boot", "bootAfterWait"}
    /\ listener = NoDaemon
    /\ phase' = [phase EXCEPT ![c] = IF @ = "bootAfterWait" THEN "done" ELSE "registered"]
    /\ listener' = c
    /\ registry' = c
    /\ UNCHANGED <<pidAlive, oldPhase, launchOverLive>>

ReadReady(c) ==
    /\ phase[c] = "registered"
    /\ phase' = [phase EXCEPT ![c] = "done"]
    /\ UNCHANGED <<pidAlive, listener, registry, oldPhase, launchOverLive>>

ReleaseOld ==
    /\ oldPhase = "serving"
    /\ listener' = NoDaemon
    /\ oldPhase' = "cleanup"
    /\ UNCHANGED <<phase, pidAlive, registry, launchOverLive>>

\* A new start can come after the old daemon removed its own entry.
\* A second stop can have captured server state before the first clears it.
RemoveOldEntry ==
    /\ oldPhase = "cleanup"
    /\ oldPhase' = "lateCleanup"
    /\ registry' = IF registry = Old THEN NoDaemon ELSE registry
    /\ UNCHANGED <<phase, pidAlive, listener, launchOverLive>>

DeregisterOld ==
    /\ oldPhase = "lateCleanup"
    /\ oldPhase' = "none"
    /\ pidAlive' = pidAlive \ {Old}
    /\ registry' = IF registry = Old THEN NoDaemon ELSE registry
    /\ UNCHANGED <<phase, listener, launchOverLive>>

Next ==
    \/ \E c \in Clients : FirstRead(c) \/ Claim(c) \/ AttachOrWait(c) \/ SelectLaunch(c) \/ Launch(c) \/ RecoveryDone(c)
                          \/ Register(c) \/ ReadReady(c) \/ WaitExpires(c)
    \/ ReleaseOld \/ RemoveOldEntry \/ DeregisterOld
    \/ UNCHANGED vars

TypeOK ==
    /\ phase \in [Clients -> {"read", "miss", "recheck", "launch", "boot", "bootAfterWait", "registered", "done", "wait"}]
    /\ pidAlive \subseteq DaemonIds
    /\ listener \in DaemonIds \cup {NoDaemon}
    /\ registry \in DaemonIds \cup {NoDaemon}
    /\ oldPhase \in {"none", "serving", "cleanup", "lateCleanup"}
    /\ launchOverLive \in BOOLEAN

OneBoot == Cardinality(Booting) <= 1
NoLaunchOverLiveRegistry == ~launchOverLive
SuccessorKeepsEntry == listener \in Clients => registry = listener
====
