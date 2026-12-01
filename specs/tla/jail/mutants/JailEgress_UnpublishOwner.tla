---- MODULE JailEgress_UnpublishOwner ----
\* Negative check: only the UnpublishOwner guard changes.
EXTENDS Naturals, FiniteSets

\* JailOwnerReap: an OwnerRecord names one process lifetime. Its child can outlive it.
\* SandboxGrantEpoch: each rebuilt environment has a fresh token for the same SessionId.
CONSTANT FirstSessionTokens
VARIABLES lane, auth, ports, peer

Sessions == 1..2
Tokens == 1..(FirstSessionTokens + 1)
OwnerRecords == 1..2
Session(t) == IF t <= FirstSessionTokens THEN 1 ELSE 2
PeerCases == {"local", "own", "other", "error"}
Lanes == {"auth", "ports", "gateway"}
PortIds == 1..2
Observations == {"live", "unknown", "ended"}
EmptyRead == [key |-> 0, id |-> 1, stage |-> "idle", sampled |-> {},
              excluded |-> {}, hadPort |-> FALSE, wasServing |-> FALSE,
              observation |-> "ended"]
EmptyRequest == [door |-> FALSE, selected |-> 0, stage |-> "idle",
                 fromPeer |-> "local", result |-> "none", wasLive |-> FALSE,
                 wasNewest |-> TRUE, wasFault |-> FALSE]

Init == /\ lane \in Lanes
        /\ auth = [order |-> [t \in Tokens |-> 0], live |-> {}, disposing |-> 0,
                   shared |-> FALSE, ca |-> FALSE, doorBound |-> FALSE,
                   doorServing |-> FALSE, slot |-> 0, firstOwner |-> 0,
                   members |-> {}, req |-> EmptyRequest, ended |-> FALSE]
        /\ ports = [phase |-> [o \in OwnerRecords |-> "new"],
                    late |-> [o \in OwnerRecords |-> "new"],
                    files |-> [o \in OwnerRecords |-> {}],
                    scan |-> [key |-> 0, observation |-> "ended"],
                    read |-> EmptyRead, wrongWithdraw |-> FALSE, sweepLoss |-> "none",
                    miss |-> "none", sampledNewPort |-> FALSE]
        /\ peer = [observed |-> "local", classified |-> FALSE]

\* sandbox/gateway.clj:178-184; loop/environment.clj:745-755.
\* Order zero means that the token has never been used. Removal does not free it.
Register(t) ==
    /\ auth.order[t] = 0
    /\ auth' = [auth EXCEPT !.order[t] = Cardinality({n \in Tokens : auth.order[n] # 0}) + 1,
                             !.live = @ \cup {t}]

\* sandbox/gateway.clj:222-229,253-266. The listener and CA are independent of tokens.
StartShared == /\ ~auth.shared
               /\ auth' = [auth EXCEPT !.shared = TRUE]
StartCA == /\ ~auth.ca
           /\ auth' = [auth EXCEPT !.ca = TRUE]

\* sandbox/gateway.clj:299-345. Reserve the port before its accept thread starts.
ReserveDoor == /\ ~auth.doorBound
               /\ auth' = [auth EXCEPT !.doorBound = TRUE]

CanUseSlot(t) == auth.slot = 0 \/ auth.slot = Session(t)

\* sandbox/gateway.clj:362-379. Fold append and the first force under the door lock.
\* No slot for another session means that it must use the shared listener.
Attach(t) ==
    /\ auth.shared /\ auth.ca /\ auth.doorBound /\ auth.disposing = 0
    /\ t \in auth.live \ auth.members
    /\ CanUseSlot(t)
    /\ auth' = [auth EXCEPT !.slot = Session(t),
                            !.firstOwner = IF @ = 0 THEN Session(t) ELSE @,
                            !.members = @ \cup {t}, !.doorServing = TRUE]

\* sandbox/gateway.clj:193-199. Lookup does not take this lock.
BeginUnregister(t) ==
    /\ auth.disposing = 0 /\ t \in auth.live
    /\ auth' = [auth EXCEPT !.disposing = t, !.members = @ \ {t}]
FinishUnregister ==
    /\ auth.disposing # 0
    /\ auth' = [auth EXCEPT !.live = @ \ {auth.disposing}, !.disposing = 0]

\* egress_proxy.clj:1252-1262. Zero stands for an absent or unknown token.
OpenShared(t) ==
    /\ auth.shared /\ auth.req.stage = "idle"
    /\ auth' = [auth EXCEPT !.req = [EmptyRequest EXCEPT !.selected = t, !.stage = "resolve"]]

DoorAdmits(c) == c \in {"local", "own"}

\* sandbox/gateway.clj:272-297; egress_proxy.clj:1334-1340.
OpenDoor(c) ==
    /\ auth.doorServing /\ auth.req.stage = "idle"
    /\ auth' = [auth EXCEPT !.req = [EmptyRequest EXCEPT !.door = TRUE, !.fromPeer = c,
                !.stage = IF DoorAdmits(c) THEN "select" ELSE "done",
                !.result = IF DoorAdmits(c) THEN "none" ELSE "deny"]]

IsNewest(t) == \A u \in auth.members : auth.order[t] >= auth.order[u]

\* sandbox/gateway.clj:317-318,370-372. The token read precedes the registry read.
ReadDoorToken(t) ==
    /\ auth.req.stage = "select"
    /\ IF auth.members = {} THEN t = 0 ELSE t \in auth.members /\ IsNewest(t)
    /\ auth' = [auth EXCEPT !.req.selected = t, !.req.stage = "resolve",
                            !.req.wasNewest = IF t = 0 THEN auth.members = {} ELSE IsNewest(t)]

TokenPolicy(t) == IF t \in auth.live THEN "session" ELSE "deny"

\* sandbox/gateway.clj:207-220; egress_proxy.clj:1258-1278.
\* Policy use can outlast this read. Record the fact at the read, not at teardown.
Resolve ==
    LET t == auth.req.selected IN
    /\ auth.req.stage = "resolve"
    /\ auth' = [auth EXCEPT !.req.stage = "done", !.req.wasLive = t \in auth.live,
                            !.req.result = TokenPolicy(t)]

\* sandbox/gateway.clj:212-215. The registered policy call can throw.
ResolveFault ==
    LET t == auth.req.selected IN
    /\ auth.req.stage = "resolve" /\ t \in auth.live
    /\ auth' = [auth EXCEPT !.req.stage = "done", !.req.wasLive = TRUE,
                            !.req.wasFault = TRUE, !.req.result = "deny"]

FinishRequest == /\ auth.req.stage = "done"
                 /\ auth' = [auth EXCEPT !.req = EmptyRequest]

\* gateway/server.clj:3013-3023. The process ends; listener lifetime ends with it.
EndProxyProcess ==
    auth' = [auth EXCEPT !.ended = TRUE, !.shared = FALSE, !.ca = FALSE,
                         !.doorBound = FALSE, !.doorServing = FALSE,
                         !.live = {}, !.members = {}, !.disposing = 0,
                         !.req = EmptyRequest]

AuthNext ==
    /\ ~auth.ended
    /\ \/ StartShared \/ StartCA \/ ReserveDoor \/ FinishUnregister
       \/ \E t \in Tokens : Register(t) \/ Attach(t) \/ BeginUnregister(t)
       \/ \E t \in Tokens \cup {0} : OpenShared(t) \/ ReadDoorToken(t)
       \/ \E c \in PeerCases : OpenDoor(c)
       \/ Resolve \/ ResolveFault \/ FinishRequest \/ EndProxyProcess

LiveOwner(o) == ports.phase[o] \in {"up", "closed"}
Serving(o, id) == ports.phase[o] = "up" /\ (id = 1 \/ ports.late[o] = "up")
OwnPorts(o) == {id \in PortIds : Serving(o, id)}

\* sandbox/gateway.clj:260-265; gateway/server/proxy.clj:174-179.
Bind(o) == /\ ports.phase[o] = "new"
           /\ ports' = [ports EXCEPT !.phase[o] = "up"]

\* An extra listener can start after this owner has published other ports.
BindLate(o) == /\ ports.phase[o] = "up" /\ ports.late[o] = "new"
               /\ ports' = [ports EXCEPT !.late[o] = "up"]
CloseLate(o) == /\ ports.phase[o] = "up" /\ ports.late[o] = "up"
                /\ ports' = [ports EXCEPT !.late[o] = "closed"]

\* sandbox/gateway.clj:99-129,161-168. Atomically replace one owner file.
\* A failed write leaves the old file, or no file. Delay or stutter models that case.
Publish(o) == /\ ports.phase[o] = "up" /\ ports.files[o] # OwnPorts(o)
              /\ ports' = [ports EXCEPT !.files[o] = OwnPorts(o)]

\* gateway/server.clj:2747-2749; gateway/server/proxy.clj:182-189.
Close(o) == /\ ports.phase[o] = "up"
            /\ ports' = [ports EXCEPT !.phase[o] = "closed"]

OwnRecord(o, key) == key = o

\* sandbox/gateway.clj:111-114,131-137,161-168. Delete only the caller's file.
Withdraw(o, key) ==
    /\ ports.phase[o] = "closed" /\ ports.files[key] # {}
    \* No check for the owner of the file.
    /\ ports' = [ports EXCEPT !.files[key] = {}, !.wrongWithdraw = @ \/ key # o]

\* An exit can skip file deletion. A new process gets a different OwnerRecord.
Exit(o) == /\ LiveOwner(o)
           /\ ports' = [ports EXCEPT !.phase[o] = "dead"]

OwnerObservation(key, obs) ==
    IF LiveOwner(key) THEN obs \in {"live", "unknown"} ELSE obs = "ended"
ReportedEnded(obs) == obs # "live"

\* sandbox/gateway.clj:142-148; sandbox/jail.clj:246-257.
\* Missing start metadata gives false even for a live ProcessHandle.
Scan(reader, key, obs) ==
    /\ LiveOwner(reader) /\ key # reader /\ ports.files[key] # {} /\ ports.scan.key = 0
    /\ OwnerObservation(key, obs)
    /\ ReportedEnded(obs)
    /\ ports' = [ports EXCEPT !.scan = [key |-> key, observation |-> obs]]
Sweep ==
    LET key == ports.scan.key IN
    /\ key # 0
    /\ ports' = [ports EXCEPT !.files[key] = {}, !.scan = [key |-> 0, observation |-> "ended"],
                              !.sweepLoss = IF ports.files[key] # {} /\ LiveOwner(key)
                                            THEN ports.scan.observation ELSE @]

\* sandbox/gateway.clj:142-148. Classify before the file read or delete.
\* Save the excluded set for diagnosis only. It is not part of the policy.
ObserveOtherOwner(reader, key, id, obs, preserveUnknown) ==
    LET delete == ports.files[key] # {} /\ ReportedEnded(obs)
                  /\ ~(preserveUnknown /\ obs = "unknown") IN
    /\ Serving(reader, 1) /\ ports.files[reader] # {} /\ reader # key
    /\ ports.read.stage = "idle" /\ ports.miss = "none"
    /\ ports.files[key] # {} => OwnerObservation(key, obs)
    /\ ports.files[key] = {} => obs = "ended"
    /\ delete => ports.scan.key = 0
    /\ ports' = [ports EXCEPT !.read = [EmptyRead EXCEPT !.key = key, !.id = id,
                      !.stage = "observed", !.observation = obs,
                      !.hadPort = id \in ports.files[key], !.excluded = IF obs = "unknown" THEN ports.files[key] ELSE {}],
                      !.scan = IF delete THEN [key |-> key, observation |-> obs] ELSE @]

IncludeFile(obs, preserveUnknown) == obs = "live" \/ (preserveUnknown /\ obs = "unknown")

\* sandbox/gateway.clj:149-158,212-215. Read the file version present now.
\* Do not check the owner again. A skipped file contributes an empty set.
ReadOtherPorts(preserveUnknown) ==
    LET r == ports.read IN
    /\ r.stage = "observed" /\ ports.scan.key = 0
    /\ ports' = [ports EXCEPT !.read.stage = "sampled",
                      !.read.sampled = IF IncludeFile(r.observation, preserveUnknown)
                                       THEN ports.files[r.key] ELSE {},
                      !.read.wasServing = Serving(r.key, r.id),
                      !.sampledNewPort = @ \/ (~r.hadPort /\ IncludeFile(r.observation, preserveUnknown)
                                                /\ r.id \in ports.files[r.key])]

\* egress_proxy.clj:306-314,367-369. Decide with the saved set, not the current file.
CheckOtherPort ==
    LET r == ports.read IN
    /\ r.stage = "sampled"
    /\ ports' = [ports EXCEPT !.read = EmptyRead,
                    !.miss = IF Serving(r.key, r.id) /\ r.id \notin r.sampled
                             THEN CASE r.id \in r.excluded -> "unknown"
                                       [] ~r.wasServing -> IF r.id \in ports.files[r.key]
                                                          THEN "after-read-published" ELSE "after-read"
                                       [] r.sampled # {} -> "update"
                                       [] OTHER -> "no-file"
                             ELSE @]

PortSteps(preserveUnknown) ==
    \/ \E o \in OwnerRecords : Bind(o) \/ BindLate(o) \/ CloseLate(o) \/ Publish(o) \/ Close(o) \/ Exit(o)
    \/ \E o, key \in OwnerRecords : Withdraw(o, key)
    \/ \E o, key \in OwnerRecords, id \in PortIds, obs \in Observations :
          ObserveOtherOwner(o, key, id, obs, preserveUnknown)
    \/ \E o, key \in OwnerRecords, obs \in Observations :
          /\ ~(preserveUnknown /\ obs = "unknown")
          /\ Scan(o, key, obs)
    \/ Sweep \/ ReadOtherPorts(preserveUnknown) \/ CheckOtherPort

PortsNext == PortSteps(FALSE)

\* PROPOSAL: keep the file and include its ports when start metadata is not available.
ProposalPortsNext == PortSteps(TRUE)

\* sandbox/gateway.clj:272-291; gateway/server.clj:2353-2369.
\* The API classifies either known jailed peer as confined. A check error gives false.
CheckGateway(c) == peer' = [observed |-> c, classified |-> c \in {"own", "other"}]

\* Each lane projects one check. Unrelated interleavings only repeat its states.
Step(portAction) ==
    \/ /\ UNCHANGED lane
       /\ CASE lane = "auth" -> AuthNext /\ UNCHANGED <<ports, peer>>
             [] lane = "ports" -> portAction /\ UNCHANGED <<auth, peer>>
             [] OTHER -> (\E c \in PeerCases : CheckGateway(c)) /\ UNCHANGED <<auth, ports>>
    \/ UNCHANGED <<lane, auth, ports, peer>>

Next == Step(PortsNext)
ProposalNext == Step(ProposalPortsNext)

TypeOK ==
    /\ lane \in Lanes
    /\ auth.order \in [Tokens -> 0..(FirstSessionTokens + 1)]
    /\ auth.live \subseteq Tokens /\ auth.members \subseteq auth.live
    /\ auth.disposing \in Tokens \cup {0}
    /\ auth.slot \in Sessions \cup {0} /\ auth.firstOwner \in Sessions \cup {0}
    /\ auth.shared \in BOOLEAN /\ auth.ca \in BOOLEAN /\ auth.ended \in BOOLEAN
    /\ auth.doorBound \in BOOLEAN /\ auth.doorServing \in BOOLEAN
    /\ auth.req \in [door : BOOLEAN, selected : Tokens \cup {0}, fromPeer : PeerCases,
                    stage : {"idle", "select", "resolve", "done"}, wasLive : BOOLEAN,
                    wasNewest : BOOLEAN, wasFault : BOOLEAN,
                    result : {"none", "session", "deny", "default"}]
    /\ ports.phase \in [OwnerRecords -> {"new", "up", "closed", "dead"}]
    /\ ports.late \in [OwnerRecords -> {"new", "up", "closed"}]
    /\ \A o \in OwnerRecords : ports.files[o] \subseteq PortIds
    /\ ports.scan \in [key : OwnerRecords \cup {0}, observation : Observations]
    /\ ports.read.key \in OwnerRecords \cup {0} /\ ports.read.id \in PortIds
    /\ ports.read.stage \in {"idle", "observed", "sampled"}
    /\ ports.read.sampled \subseteq PortIds /\ ports.read.excluded \subseteq PortIds
    /\ ports.read.hadPort \in BOOLEAN /\ ports.read.wasServing \in BOOLEAN
    /\ ports.sampledNewPort \in BOOLEAN
    /\ ports.read.observation \in Observations
    /\ ports.wrongWithdraw \in BOOLEAN /\ ports.sweepLoss \in Observations \cup {"none"}
    /\ ports.miss \in {"none", "after-read", "after-read-published", "update", "no-file", "unknown"}
    /\ peer \in [observed : PeerCases, classified : BOOLEAN]

StaleTokenDenied ==
    (auth.req.stage = "done" /\ ~auth.req.wasLive) => auth.req.result = "deny"
PolicyFaultDenied == auth.req.wasFault => auth.req.result = "deny"
DoorOwnerSticky == auth.slot = auth.firstOwner
DoorSessionIsolated ==
    (auth.req.door /\ auth.req.result = "session") => Session(auth.req.selected) = auth.firstOwner
DoorSelectsNewest == auth.req.wasNewest
DoorPeerFailClosed ==
    (auth.req.door /\ auth.req.fromPeer \in {"other", "error"}) =>
        (auth.req.stage = "done" /\ auth.req.result = "deny")
OwnTeardownOnly == ~ports.wrongWithdraw
SweepNoKnownLive == ports.sweepLoss # "live"
SweepEndedOnly == ports.sweepLoss = "none"
GatewayClassifiesKnownOnly == peer.classified = (peer.observed \in {"own", "other"})

\* Stronger coverage claim made by the comments in sandbox/gateway.clj:81-84,170-174.
AllListeningPeerPortsReserved == ports.miss = "none"
NoMissingFileMiss == ports.miss # "no-file"
NoBindAndPublishAfterReadMiss == ports.miss # "after-read-published"
NoUnknownMetadataMiss == ports.miss # "unknown"
NoLateUpdateMiss == ports.miss # "update"
NeverSampledNewPort == ~ports.sampledNewPort
====
