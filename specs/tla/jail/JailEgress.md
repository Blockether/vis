# Jail egress

The shared listener uses a live token to select a session policy. A front door
keeps its first session for the life of the process. A process withdraws its own
port record. A reader keeps and uses a readable record when the owner's start
time is unknown.

## Code map

Engine paths start at `src/com/blockether/vis/internal`.

| Model step | Code |
| --- | --- |
| Register or remove an environment token | `sandbox/gateway.clj:165–187`; `loop/environment.clj:390–391,764–774`. Two tokens for one session can overlap. |
| Publish the shared proxy's bound port, then start service | `sandbox/gateway.clj:242–262`. On failure the bound socket closes. |
| Reserve front doors before their accept loops start. Attach a token to the first session's slot. | `sandbox/gateway.clj:295–379` |
| Classify the peer, select a token, read the registry or deny on policy error | `sandbox/gateway.clj:194–209,268–315,367–373` |
| Classify a known jail connection on the Gateway API. A peer lookup error does not classify it as jailed. | `sandbox/gateway.clj:268–287`; `gateway/server.clj:2346–2371` |
| Start Jetty, then publish the control-plane port through proxy sync | `gateway/server.clj:2252–2264,2596–2617,2641–2645`; `gateway/server/proxy.clj:116–122,175–185` |
| Bind the optional forward proxy, publish its port, then start service | `gateway/server/proxy.clj:124–156` |
| Replace one owner record or withdraw the caller's record | `sandbox/gateway.clj:98–122,147–155`; `gateway/server/proxy.clj:187–194` |
| Retain unknown owners. Reclaim a record only on a confirmed ended owner. | `sandbox/jail.clj:242–252`; `sandbox/gateway.clj:124–145` |
| Include the saved reserved-port set and the fresh set at address validation. Deny if the fresh lookup throws. | `sandbox/gateway.clj:157–163,194–204`; `sandbox/egress_proxy.clj:306–318` |

## Baseline finding: control-plane publication follows service start

`AllListeningPeerPortsReserved` fails. The checker shows that Jetty can serve
while its control-plane port is still absent from the peer registry. In that
interval, the other proxy's policy read and address-time recheck can both lack
the port. Jetty starts before `proxy-api/sync!`; the recheck can see only the
published record (`gateway/server.clj:2596–2617,2641–2645`;
`gateway/server/proxy.clj:116–122,175–185`; `sandbox/gateway.clj:124–145,157–163`;
`sandbox/egress_proxy.clj:306–318`). This is a deny-policy coverage gap. It does
not show that the target listener accepts the connection or that anyone has
access to the Gateway API.

A successful peer publication between the policy read and address check no
longer gives the old stale-cache witness: the fresh set denies that port.
A known record with unreadable owner start metadata also no longer gives the
old record-loss witness: an unknown owner keeps its record and ports.

**PROPOSAL (not modeled):** Publish the control-plane port before it can
serve. Do not start service if the required publication fails.

## Bounds and assumptions

- Three projections: token and door authorization, peer-port coverage, and
  Gateway API classification. Only one changes in each run. Port coverage
  covers the control plane and optional forward proxy only. It assumes a live
  proxy and a valid policy. Peer coverage for the shared proxy and front doors
  is outside this check. The model does not simulate traffic,
  authentication, request routing or composed product behavior.
- Two `SessionId` values, two tokens for the first session, one token for the
  second, one door, one shared listener, one CA and one active authorization
  request. A token belongs to one session for its whole life. The fixture does
  not reuse tokens or cancel accepted requests after unregister.
- Two `OwnerRecord` values, one control-plane port and one optional proxy port
  per owner, one policy read and one pending record removal. A bound proxy can
  have a published port before it starts service. A control-plane port can
  serve before publication. A failed write leaves the previous complete file
  or no file. An ended owner cannot become live again under the same record.
- The first policy sample can separate owner classification from file read.
  The address check treats a fresh port read and its decision as one action.
  The model includes a fresh lookup exception. It does not model an individual
  unreadable port file: the real port reader can skip that file without an
  exception (`sandbox/gateway.clj:135–143`). It does not check direct loopback
  snapshots, port reuse or arbitrary external file changes.
- Native peer classification is a symbolic input. See `Jail.java:415–440`
  under `src/java/com/blockether/vis/jail`. Direct native networking, live
  gateway tests and progress properties were not run.

## EveryState checks

Run `bin/check-tla --only JailEgress` from Vis. The baseline passes exhaustively
(58,881 distinct states). It checks `TypeOK`, `DoorSessionIsolated`, and the
other baseline invariants in the table. The adversarial config also checks
`AllListeningPeerPortsReserved` and stops on its witness (6,619 distinct
states). The runner expects that failure.

| Mutant suffix | Expected failed invariant |
| --- | --- |
| `ForeignPeer` | `DoorPeerFailClosed` |
| `GatewayFallback` | `GatewayClassifiesKnownOnly` |
| `Newest` | `DoorSelectsNewest` |
| `NoCachedSet` | `CachedPortDenied` |
| `NoRefresh` | `FreshPublishedPortDenied` |
| `OpenOnRefreshError` | `RefreshErrorDenied` |
| `PeerError` | `DoorPeerFailClosed` |
| `ServeBeforePublish` | `ExtraPortPublishedBeforeServe` |
| `SlotOwner` | `DoorOwnerSticky` |
| `SweepLive` | `SweepNoKnownLive` |
| `SweepUnknown` | `SweepEndedOnly` |
| `UnpublishOwner` | `OwnTeardownOnly` |

The cases below are in `faults/`.

| Case suffix | Expected failed invariant |
| --- | --- |
| `PolicyFault` | `PolicyFaultDenied` |
| `UnknownCoverage` | `NoUnknownMetadataMiss` |
| `StaleToken` | `StaleTokenDenied` |
