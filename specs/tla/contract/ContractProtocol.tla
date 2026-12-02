---- MODULE ContractProtocol ----
EXTENDS Naturals

\* Gateway and client check the version floors from one protocol handshake.
\* See ContractProtocol.md for source and the limits of this check.
CONSTANT Versions
VARIABLES gateway, client, route, decision, verdict

Builds == [version: Versions, floor: {0} \union Versions]
PeerAdvertised == client.version # 0
EffectiveFloor(build) == IF build.floor = 0 THEN build.version ELSE build.floor
GatewayFloor == EffectiveFloor(gateway)
ClientFloor == EffectiveFloor(client)

\* The long conversion of a missing version throws if it is reached.
CompareFloors == IF ~PeerAdvertised THEN "500"
                 ELSE IF client.version >= GatewayFloor /\ gateway.version >= ClientFloor
                      THEN "answer" ELSE "426"

Init == /\ gateway \in Builds
        /\ client \in [version: {0} \union Versions, floor: {0} \union Versions]
        /\ gateway.floor <= gateway.version /\ client.floor <= client.version
        /\ route \in {"api", "discovery"}
        /\ decision = "pending" /\ verdict = "pending"

\* The discovery route is exempt. For an API request, the header adapter
\* calls the shared verdict. See gateway/server.clj:1647-1686.
Gate == /\ decision = "pending"
        /\ decision' = IF route = "discovery" THEN "answer"
                       ELSE IF ~PeerAdvertised THEN "426" ELSE CompareFloors
        /\ UNCHANGED <<gateway, client, route, verdict>>

\* A current client can compare the advertised handshake. SDK requires
\* the explicit min_client field; its zero (absent) case is not in this action.
Judge == /\ decision = "answer" /\ route = "discovery"
         /\ PeerAdvertised /\ gateway.floor # 0 /\ client.floor # 0
         /\ verdict = "pending"
         /\ verdict' = IF gateway.version < client.floor \/ gateway.floor > client.version
                        THEN "refuse" ELSE "accept"
         /\ UNCHANGED <<gateway, client, route, decision>>

Done == /\ decision # "pending"
        /\ UNCHANGED <<gateway, client, route, decision, verdict>>
Next == Gate \/ Judge \/ Done

Admitted == route = "api" /\ decision = "answer"
UnversionedCallGets426 == route = "api" /\ ~PeerAdvertised /\ decision # "pending"
                          => decision = "426"
GatewayClientFloor == Admitted /\ PeerAdvertised => client.version >= GatewayFloor
ClientGatewayFloor == Admitted /\ PeerAdvertised => gateway.version >= ClientFloor
DiscoveryAlwaysAnswers == route = "discovery" /\ decision # "pending"
                          => decision = "answer"
CompatibleCallAnswers == (route = "api" /\ decision # "pending" /\ PeerAdvertised
                          /\ ClientFloor <= gateway.version /\ GatewayFloor <= client.version)
                         => decision = "answer"
ClientVerdictAgrees == verdict # "pending" =>
                         ((verdict = "accept") = (ClientFloor <= gateway.version
                                                   /\ GatewayFloor <= client.version))
====
