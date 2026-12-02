---- MODULE JailEgress ----
EXTENDS Naturals, FiniteSets

\* JailOwnerReap: an OwnerRecord names one process lifetime. Its child can outlive it.
\* SandboxGrantEpoch: each rebuilt environment has a fresh token for the same SessionId.
CONSTANTS FirstSessionTokens, RequireControlPublication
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
                    miss |-> "none", missedRefresh |-> FALSE, allowedFault |-> FALSE,
                     missedCached |-> FALSE, servedUnpublished |-> FALSE]
        /\ peer = [observed |-> "local", classified |-> FALSE]

\* sandbox/gateway.clj:165-171; loop/environment.clj:764-774.
\* Order zero means that the token has never been used. Removal does not free it.
Register(t) ==
    /\ auth.order[t] = 0
    /\ auth' = [auth EXCEPT !.order[t] = Cardinality({n \in Tokens : auth.order[n] # 0}) + 1,
                             !.live = @ \cup {t}]

\* sandbox/gateway.clj:211-218,242-262. The listener and CA are independent of tokens.
StartShared == /\ ~auth.shared
               /\ auth' = [auth EXCEPT !.shared = TRUE]
StartCA == /\ ~auth.ca
           /\ auth' = [auth EXCEPT !.ca = TRUE]

\* sandbox/gateway.clj:295-315,322-344,367-372. Reserve the port before its accept thread starts.
ReserveDoor == /\ ~auth.doorBound
               /\ auth' = [auth EXCEPT !.doorBound = TRUE]

CanUseSlot(t) == auth.slot = 0 \/ auth.slot = Session(t)

\* sandbox/gateway.clj:361-378. Fold append and the first force under the door lock.
\* No slot for another session means that it must use the shared listener.
Attach(t) ==
    /\ auth.shared /\ auth.ca /\ auth.doorBound /\ auth.disposing = 0
    /\ t \in auth.live \ auth.members
    /\ CanUseSlot(t)
    /\ auth' = [auth EXCEPT !.slot = Session(t),
                            !.firstOwner = IF @ = 0 THEN Session(t) ELSE @,
                            !.members = @ \cup {t}, !.doorServing = TRUE]

\* sandbox/gateway.clj:180-186. Lookup does not take this lock.
BeginUnregister(t) ==
    /\ auth.disposing = 0 /\ t \in auth.live
    /\ auth' = [auth EXCEPT !.disposing = t, !.members = @ \ {t}]
FinishUnregister ==
    /\ auth.disposing # 0
    /\ auth' = [auth EXCEPT !.live = @ \ {auth.disposing}, !.disposing = 0]

\* egress_proxy.clj:1256-1266. Zero stands for an absent or unknown token.
OpenShared(t) ==
    /\ auth.shared /\ auth.req.stage = "idle"
    /\ auth' = [auth EXCEPT !.req = [EmptyRequest EXCEPT !.selected = t, !.stage = "resolve"]]

DoorAdmits(c) == c \in {"local", "own"}

\* sandbox/gateway.clj:268-293; egress_proxy.clj:1346-1352.
OpenDoor(c) ==
    /\ auth.doorServing /\ auth.req.stage = "idle"
    /\ auth' = [auth EXCEPT !.req = [EmptyRequest EXCEPT !.door = TRUE, !.fromPeer = c,
                !.stage = IF DoorAdmits(c) THEN "select" ELSE "done",
                !.result = IF DoorAdmits(c) THEN "none" ELSE "deny"]]

IsNewest(t) == \A u \in auth.members : auth.order[t] >= auth.order[u]

\* sandbox/gateway.clj:311-312,369-372. The token read precedes the registry read.
ReadDoorToken(t) ==
    /\ auth.req.stage = "select"
    /\ IF auth.members = {} THEN t = 0 ELSE t \in auth.members /\ IsNewest(t)
    /\ auth' = [auth EXCEPT !.req.selected = t, !.req.stage = "resolve",
                            !.req.wasNewest = IF t = 0 THEN auth.members = {} ELSE IsNewest(t)]

TokenPolicy(t) == IF t \in auth.live THEN "session" ELSE "deny"

\* sandbox/gateway.clj:194-209; egress_proxy.clj:1262-1282.
\* Policy use can outlast this read. Record the fact at the read, not at teardown.
Resolve ==
    LET t == auth.req.selected IN
    /\ auth.req.stage = "resolve"
    /\ auth' = [auth EXCEPT !.req.stage = "done", !.req.wasLive = t \in auth.live,
                            !.req.result = TokenPolicy(t)]

\* sandbox/gateway.clj:199-204. The registered policy call can throw.
ResolveFault ==
    LET t == auth.req.selected IN
    /\ auth.req.stage = "resolve" /\ t \in auth.live
    /\ auth' = [auth EXCEPT !.req.stage = "done", !.req.wasLive = TRUE,
                            !.req.wasFault = TRUE, !.req.result = "deny"]

FinishRequest == /\ auth.req.stage = "done"
                 /\ auth' = [auth EXCEPT !.req = EmptyRequest]

\* gateway/server.clj:3114-3126. The process ends; listener lifetime ends with it.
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

LiveOwner(o) == ports.phase[o] \in {"bound", "up", "closed"}
Serving(o, id) == ports.phase[o] = "up" /\ (id = 1 \/ ports.late[o] = "up")
OwnPorts(o) == {1} \cup (IF ports.late[o] \in {"bound", "up"} THEN {2} ELSE {})

\* gateway/server.clj:2252-2279. Open the connectors, publish their ports,
\* then start the server. Publication failure cannot start service.
Bind(o) == /\ ports.phase[o] = "new"
           /\ ports' = [ports EXCEPT !.phase[o] = "bound"]
Serve(o) == /\ ports.phase[o] = "bound"
            /\ ~RequireControlPublication \/ 1 \in ports.files[o]
            /\ ports' = [ports EXCEPT !.phase[o] = "up"]

\* gateway/server/proxy.clj:124-155. The optional proxy binds, publishes,
\* then starts service. Failure before publication does not start service.
BindLate(o) == /\ ports.phase[o] = "up" /\ ports.late[o] = "new"
               /\ ports' = [ports EXCEPT !.late[o] = "bound"]
ServeLate(o, requirePublish) ==
    /\ ports.phase[o] = "up" /\ ports.late[o] = "bound"
    /\ requirePublish
    /\ ports' = [ports EXCEPT !.late[o] = "up", !.servedUnpublished = @ \/ 2 \notin ports.files[o]]
CloseLate(o) == /\ ports.phase[o] = "up" /\ ports.late[o] \in {"bound", "up"}
                /\ ports' = [ports EXCEPT !.late[o] = "closed"]

\* sandbox/gateway.clj:98-114,147-155. Atomically replace one owner file.
\* A failed write leaves the old file, or no file. Delay or stutter models that case.
Publish(o) == /\ ports.phase[o] \in {"bound", "up"} /\ ports.files[o] # OwnPorts(o)
              /\ ports' = [ports EXCEPT !.files[o] = OwnPorts(o)]

\* gateway/server/proxy.clj:190-197; sandbox/gateway.clj:397-418.
Close(o) == /\ ports.phase[o] \in {"bound", "up"}
            /\ ports' = [ports EXCEPT !.phase[o] = "closed"]

OwnRecord(o, key) == key = o

\* sandbox/gateway.clj:116-122. Delete only the caller's file.
Withdraw(o, key) ==
    /\ ports.phase[o] = "closed" /\ ports.files[key] # {}
    /\ OwnRecord(o, key)
    /\ ports' = [ports EXCEPT !.files[key] = {}, !.wrongWithdraw = @ \/ key # o]

\* An exit can skip file deletion. A new process gets a different OwnerRecord.
Exit(o) == /\ LiveOwner(o)
           /\ ports' = [ports EXCEPT !.phase[o] = "dead"]

OwnerObservation(key, obs) ==
    IF LiveOwner(key) THEN obs \in {"live", "unknown"} ELSE obs = "ended"
ReportedEnded(obs) == obs = "ended"
IncludeFile(obs) == obs \in {"live", "unknown"}

\* sandbox/gateway.clj:124-145; sandbox/jail.clj:242-252.
\* Only confirmed death permits removal. Keep files when start time is unknown.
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

\* sandbox/gateway.clj:124-145,157-163,194-204. Sample the published
\* record at policy resolution. Later validation also reads current records.
ObserveOtherOwner(reader, key, id, obs) ==
    /\ Serving(reader, 1) /\ ports.files[reader] # {} /\ reader # key
    /\ ports.read.stage = "idle" /\ ports.miss = "none"
    /\ IF ports.files[key] = {} THEN obs = "ended" ELSE OwnerObservation(key, obs)
    /\ ports' = [ports EXCEPT !.read = [EmptyRead EXCEPT !.key = key, !.id = id,
                      !.stage = "observed", !.observation = obs]]

ReadOtherPorts ==
    LET r == ports.read IN
    /\ r.stage = "observed"
    /\ ports' = [ports EXCEPT !.read.stage = "sampled",
                      !.read.sampled = IF IncludeFile(r.observation) THEN ports.files[r.key] ELSE {}]

\* egress_proxy.clj:306-318. Either reserved set denies the port. If the
\* refresh itself throws, deny. An absent record is not a refresh exception.
CheckOtherPort(obs, ok, useCached, useFresh, failClosed) ==
    LET r == ports.read
        published == r.id \in ports.files[r.key] /\ obs # "ended"
        cached == r.id \in r.sampled
        current == ok /\ published /\ IncludeFile(obs)
        denied == (useCached /\ cached) \/ (useFresh /\ current) \/ (failClosed /\ ~ok)
    IN /\ r.stage = "sampled"
       /\ IF ports.files[r.key] = {} THEN obs = "ended" ELSE OwnerObservation(r.key, obs)
       /\ ports' = [ports EXCEPT !.read = EmptyRead,
                       !.miss = IF ~denied /\ Serving(r.key, r.id)
                                 THEN IF published /\ obs = "unknown" THEN "unknown"
                                      ELSE IF published THEN "published" ELSE "unpublished"
                                 ELSE @,
                       !.missedRefresh = @ \/ (~denied /\ current),
                       !.allowedFault = @ \/ (~denied /\ ~ok),
                       !.missedCached = @ \/ (~denied /\ cached)]

PortsNext ==
    \/ \E o \in OwnerRecords : Bind(o) \/ Serve(o) \/ BindLate(o) \/ ServeLate(o, 2 \in ports.files[o])
                               \/ CloseLate(o) \/ Publish(o) \/ Close(o) \/ Exit(o)
    \/ \E o, key \in OwnerRecords : Withdraw(o, key)
    \/ \E o, key \in OwnerRecords, id \in PortIds, obs \in Observations :
          ObserveOtherOwner(o, key, id, obs)
    \/ \E o, key \in OwnerRecords, obs \in Observations : Scan(o, key, obs)
    \/ Sweep \/ ReadOtherPorts
    \/ \E obs \in Observations, ok \in BOOLEAN : CheckOtherPort(obs, ok, TRUE, TRUE, TRUE)

\* sandbox/gateway.clj:268-287; gateway/server.clj:2383-2402.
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
    /\ ports.phase \in [OwnerRecords -> {"new", "bound", "up", "closed", "dead"}]
    /\ ports.late \in [OwnerRecords -> {"new", "bound", "up", "closed"}]
    /\ \A o \in OwnerRecords : ports.files[o] \subseteq PortIds
    /\ ports.scan \in [key : OwnerRecords \cup {0}, observation : Observations]
    /\ ports.read.key \in OwnerRecords \cup {0} /\ ports.read.id \in PortIds
    /\ ports.read.stage \in {"idle", "observed", "sampled"}
    /\ ports.read.sampled \subseteq PortIds
    /\ ports.missedRefresh \in BOOLEAN /\ ports.allowedFault \in BOOLEAN
    /\ ports.missedCached \in BOOLEAN /\ ports.servedUnpublished \in BOOLEAN
    /\ ports.read.observation \in Observations
    /\ ports.wrongWithdraw \in BOOLEAN /\ ports.sweepLoss \in Observations \cup {"none"}
    /\ ports.miss \in {"none", "unpublished", "published", "unknown"}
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

\* Peer coverage for the control plane and optional forward proxy only.
AllListeningPeerPortsReserved == ports.miss = "none"
NoUnknownMetadataMiss == ports.miss # "unknown"
FreshPublishedPortDenied == ~ports.missedRefresh
CachedPortDenied == ~ports.missedCached
RefreshErrorDenied == ~ports.allowedFault
ExtraPortPublishedBeforeServe == ~ports.servedUnpublished
====
