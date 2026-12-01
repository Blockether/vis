# Jail egress

The shared listener uses a live token to select a session policy. A front door keeps its first session for the life of the process. A process withdraws only its own port record. Today a reader can remove a record when it cannot read the owner's start time.

## Code map

Paths start at `src/com/blockether/vis/internal/` unless stated otherwise.

| Model step | Code |
| --- | --- |
| Register a new token or replace its environment | `sandbox/gateway.clj:178-184`; `loop/environment.clj:745-768`. Replacement registers a new token. The two tokens can overlap. |
| Remove a token | `sandbox/gateway.clj:186-205`; `loop/environment.clj:382-384`; `foundation/shell.clj:2615-2626`. A door can observe removal from its list before removal from the registry. |
| Start the shared listener and CA | `sandbox/gateway.clj:222-229,253-266`; `sandbox/egress_proxy.clj:1308-1348`. |
| Reserve and serve a door | `sandbox/gateway.clj:299-379`. A reserved socket need not accept requests. A door with no live token stays reserved and denies requests. A session without a slot uses the shared listener. |
| Admit a peer, select a token, read the registry or deny on a policy error | `sandbox/gateway.clj:207-220,272-321`; `sandbox/egress_proxy.clj:1158-1173,1252-1278,1334-1340`. The model can pause between the token read and the registry read. The registered policy call can throw after lookup. |
| Set a different fallback on the Gateway API | `sandbox/gateway.clj:272-297`; `gateway/server.clj:2353-2369`. A native check error denies a door request. On the Gateway API, the same error does not classify the connection as jailed. This is not a decision about API authentication. |
| Bind, publish, and withdraw | `sandbox/gateway.clj:92-137,161-176,253-266,328-345,398-419`; `gateway/server/proxy.clj:153-189`. A successful write replaces one file with one atomic move. File names use the process owner, not the port, the session, or `VIS_HOME`. |
| Check the other process's port, or remove its dead record | `sandbox/gateway.clj:139-176,212-215`; `sandbox/egress_proxy.clj:306-314,367-369`. Missing start metadata makes `live-owner?` return false (`sandbox/jail.clj:246-257`). The model separates owner classification, deletion when indicated, a file sample when included, and use of the policy snapshot. It does not check the owner again at the sample. |
| Close or exit | `gateway/server.clj:2747-2749,3013-3023`. The server stop path updates the extra reserved ports and the daemon exits. Do not assume that it calls `sandbox/gateway.clj:398-419`; no call was found in the production source. An owner file can remain after exit. |

## Findings in today's code

These findings concern policy coverage only. They do not show a connection that passes the target listener's independent checks or access to the Gateway API.

1. **First publication.** A binds and publishes. B binds. A takes a policy snapshot before B publishes. A's later port check does not reserve B's port. Startup and publication are separate, and a publication error only logs (`sandbox/gateway.clj:99-129,253-266`; `sandbox/egress_proxy.clj:1308-1312,1342-1347`).
2. **Bind after the snapshot.** A binds and publishes, then takes a policy snapshot. B binds and publishes. A's later check still uses the saved set. Publication before the decision does not repair that set (`sandbox/gateway.clj:139-176,212-215`; `sandbox/egress_proxy.clj:306-314,367-369`).
3. **Later update.** A publishes its first port, then starts another listener. B takes a snapshot from A's old file and checks the new port. The old file is valid but does not yet list the new port. This has the same start-before-publish order as the first publication (`sandbox/gateway.clj:253-266,328-345`; `gateway/server/proxy.clj:170-179`). The model also allows a later replacement that removes the stopped extra listener's port.
4. **Missing start metadata, conditional.** A binds and publishes. A stays live, but the start time is not available when B checks the owner. `process-owner` then returns nil and `live-owner?` returns false (`sandbox/jail.clj:246-257`). B excludes the file and deletes it (`sandbox/gateway.clj:142-148`). The model finds both a deleted live record and an omitted live port in the policy result. No check established how often the host withholds this metadata.

A defensive port test can pause publication after a stub binds, capture a peer policy snapshot, and check its deny decision. To test the owner check, make the live fixture owner's start time unavailable and verify that the reader does not delete the file. No such runtime tests were run in this task.

## PROPOSAL: keep and use the file when liveness is unknown

`ProposalNext` keeps an owner file if start metadata is not available and uses its readable ports in the current policy snapshot. It still removes files of confirmed ended owners. `SweepEndedOnly` and `NoUnknownMetadataMiss` both pass. The coverage invariant applies to a port listed in the owner file at the unknown observation and still serving at decision time. It does not cover unpublished ports, unreadable records, or stale snapshots unrelated to missing metadata. The `UnknownCoverage` mutant keeps the file but excludes it from the snapshot; retention still holds and the coverage invariant fails. The proposal can reserve extra ports for uncertain owners. This proposal is not the baseline and does not change product code.

## Classification and file sampling are separate

`ObserveOtherOwner` records the owner check. `ReadOtherPorts` uses that result and samples the file version available at that later step. `CheckOtherPort` uses only the saved set. The focused reachability check `NeverSampledNewPort` fails as expected: A publishes its first port and binds a second port. B classifies A as live. A publishes the new file. B reads that file and gets the second port. This is a witness for the new interleaving, not a defect.

## Bounds and assumptions

- Three separate state projections: authorization, port records, and Gateway API classification. Only one projection changes in a run. The port check is conditional on a live proxy and a valid policy. The model does not check end-to-end network access or composed liveness.
- Two `SessionId` values, two token generations for the first session and one for the second, one door, one shared listener, one CA, and one request in the authorization projection. Production reserves 256 doors at once. One door is enough to check slot exhaustion and subsequent ownership. Listener and CA startup success are abstracted as state changes.
- A token belongs to one session for its whole life. The callers generate fresh UUIDs and supply the correct session ID. Token collisions, token disclosure, and direct calls with an incorrect session ID are outside the model. Registration order is a label on each token. The model does not require that the insertion order of concurrent registry writes match that label.
- The request uses the policy found at the registry read. This is not a claim that unregister cancels an already accepted request or closes a tunnel. Opening or stopping an individual socket is not tested. The modeled registered policy call can fail after lookup and return a deny sentinel. This is not a guarantee of successful resolution or a model of every exception in the proxy handler. Trusted extension request/response filters (`sandbox/egress_proxy.clj:381-422`) do not assign a session and are outside the model.
- Two process lifetimes with distinct `OwnerRecord` values, two listener ports per lifetime (one initial, one later), one file per lifetime, one saved policy snapshot, and one pending file removal. The model includes an initial write, later atomic replacements, and withdrawal. A failed or delayed write has no file effect; the last version stays readable if there was one. An unreadable record is outside this revision. A successful read samples one record, not an atomic directory snapshot. Each owner and listener has at most one start and one end. Port reuse, repeated listener relocation, and external writers are outside the model.
- A dead record never names a live process again (`sandbox/jail.clj:246-257`). When start metadata is available, the model takes the reported result as correct. An unavailable start time can produce an unknown observation for a live owner. The baseline translates unknown into `live-owner? = false`: `SweepNoKnownLive` does not promise that an unknown owner keeps its file. The broader `SweepEndedOnly` is checked separately and fails on today's code.
- Native peer outcomes are local (not classified as jailed), same-owner jailed, other-owner jailed, or error. The macOS check uses the socket holder and jail marks. The pinned runtime (`6f482ae`, `src/java/com/blockether/vispython/Jail.java:407-430`) returns false off macOS. This model does not test the native scan, Linux network namespace isolation and transport, or Windows network isolation.
- No fairness or progress claims. Stuttering is allowed. No runtime network probe, JVM test, or native test was run.

## EveryState results

Each mutant changes one decision. `UnknownCoverage` uses the proposal and checks retention and coverage; the other mutants use the baseline checks. A failure shows a counterexample, not an exhaustive count. Time is checker time.

| Configuration or focused check | Verdict | Distinct / generated | Depth | Time |
| --- | --- | ---: | ---: | ---: |
| `JailEgress.cfg` | PASS, exhaustive | 326,264 / 1,721,031 | 25 | 1188.682 ms |
| `JailEgress.adversarial.cfg` | FAIL: `AllListeningPeerPortsReserved` | 2,425 / 7,618 | 7 | 16.094 ms |
| `JailEgress_StaleToken.cfg` | FAIL: `StaleTokenDenied` | 89 / 155 | 4 | 9.913 ms |
| `JailEgress_SlotOwner.cfg` | FAIL: `DoorOwnerSticky` | 2,638 / 8,221 | 8 | 18.059 ms |
| `JailEgress_Newest.cfg` | FAIL: `DoorSelectsNewest` | 12,443 / 41,678 | 10 | 40.670 ms |
| `JailEgress_PeerError.cfg` | FAIL: `DoorPeerFailClosed` | 1,130 / 3,273 | 7 | 12.709 ms |
| `JailEgress_UnpublishOwner.cfg` | FAIL: `OwnTeardownOnly` | 1,021 / 2,986 | 6 | 11.384 ms |
| `JailEgress_SweepLive.cfg` | FAIL: `SweepNoKnownLive` | 1,050 / 3,037 | 6 | 13.718 ms |
| `JailEgress_ForeignPeer.cfg` | FAIL: `DoorPeerFailClosed` | 1,129 / 3,272 | 7 | 16.304 ms |
| `JailEgress_GatewayFallback.cfg` | FAIL: `GatewayClassifiesKnownOnly` | 15 / 18 | 2 | 7.436 ms |
| `JailEgress_PolicyFault.cfg` | FAIL: `PolicyFaultDenied` | 245 / 522 | 5 | 7.508 ms |
| `JailEgress_UnknownCoverage.cfg` | FAIL: `NoUnknownMetadataMiss` | 4,852 / 16,413 | 8 | 22.001 ms |
| First publication | FAIL: `NoMissingFileMiss` | 2,425 / 7,618 | 7 | 13.679 ms |
| Bind and publish after snapshot | FAIL: `NoBindAndPublishAfterReadMiss` | 5,485 / 18,017 | 8 | 21.353 ms |
| Late port update | FAIL: `NoLateUpdateMiss` | 10,027 / 34,348 | 9 | 32.395 ms |
| Baseline live record retention | FAIL: `SweepEndedOnly` | 1,038 / 3,025 | 6 | 10.721 ms |
| Baseline unknown-observation coverage | FAIL: `NoUnknownMetadataMiss` | 11,307 / 37,854 | 9 | 56.041 ms |
| Publication between owner check and file read | FAIL: `NeverSampledNewPort` | 10,004 / 34,296 | 9 | 35.628 ms |
| Proposal live record retention | PASS, exhaustive | 91,354 / 430,031 | 23 | 288.597 ms |
| Proposal unknown-observation coverage | PASS, exhaustive | 91,354 / 430,031 | 23 | 314.771 ms |

Run from the EveryState checkout:

```sh
PYTHONPATH=src .venv/bin/python -c 'import sys, vis_everystate as t; v=t.check(sys.argv[1], config=sys.argv[2] if len(sys.argv)>2 else None); print(v.headline); print(*v.story, sep=chr(10))' /absolute/path/JailEgress.tla
```

Pass a config path as the second argument to select the adversarial config. To check a mutant, pass its module path instead. Each module in `mutants/` has a matching config.

For each focused baseline check, append the named invariant to the contents of `JailEgress.cfg` and pass that text as `config` to `t.check`. For proposal checks, change `NEXT Next` to `NEXT ProposalNext`, then append `SweepEndedOnly` for retention and both `SweepEndedOnly` and `NoUnknownMetadataMiss` for retention and coverage. Check each invariant separately so that the first counterexample does not hide the others.
