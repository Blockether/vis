# Gateway replay and live delivery

## Promise

For one connected client, normal event cursors increase. During the change from replay to live delivery, each eligible event is sent, queued, or covered by an explicit replay gap. A full live queue closes the connection. When a replay body is no longer retained, the server does not read it. An invalid wire payload cannot take a sequence number or enter the ring.

## Current code

Paths in this table start at `src/com/blockether/vis/internal/gateway/`, except for `wire.clj`, which is in `packages/vis-contract/src/com/blockether/vis/contract/`.

| Model action | Source | Rule |
|---|---|---|
| `Publish`, `RejectWire` | `state.clj:1034–1046,1283–1333`; `wire.clj:60–93`; `event_store.clj:42–82`; `replay_ring.clj:107–189` | Convert the payload before taking the lock. A wire key collision throws before the sequence changes. The lock covers sequence allocation, descriptor retention and fan-out. If body storage returns a missing descriptor, clear the ring and advance its floor to the current seq, but still fan out the canonical event. |
| `Resolve` | `server.clj:803–850,1023–1031`; `state.clj:1733–1769` | Resolve a requested cursor before capture. A negative, ahead or old cursor can start from the running turn, or from the current high-water if it is idle. |
| `Capture` | `state.clj:1052–1071,1124–1129,1500–1517,1528–1531` | Capture the ring descriptors and their `through` and `floor` values under the same lock as sink registration. Settled mode omits stream frames for a turn whose terminal is in the captured window. |
| `Ready` | `server.clj:1033–1042` | Send the effective cursor first. Then send a gap if the requested or effective cursor is below the captured floor, or if the requested cursor was ahead. |
| `ReadPage`, `ReadCorrupt` | `state.clj:1073–1082,1098–1116,1131–1144`; `server.clj:1044–1055` | Check and read under one lock. A damaged body clears the current ring; a retired descriptor stops the old plan. Both paths attempt a repair marker at the captured `through`. `WriteGap` records coverage only when the normal seq guard accepts that marker. |
| `WritePage`, `Live`, `Drain`, `Disconnect` | `server.clj:727–765,993–1019,1044–1077`; `server/transport/sse.clj:53–72` | Use one socket writer. End replay before the live queue is drained. Skip an event at or below the last cursor. Elision keeps the cursor. A full queue closes the connection. |

## Bounds and results

One `SessionId`, one turn, one client, one snapshot key, one row per page. Appenders have no private cursor state and share one lock. The initial stress request can be negative, zero or ahead. A reconnect uses the last delivered cursor. Replay does not claim delivery before capture for unretained frames or frames that settled mode omits. `NoSilentHole` checks at live cutover and after each live step. It includes frames published after capture, even if they do not enter the ring. A corrupt body can clear the ring while the already-captured live queue still holds recent frames. A descriptor write failure can also land between cursor resolution and capture. `CapturedFloorReported` checks the floor from the capture, not the earlier cursor read. The focused `MissingRace` check exercises that order.

Checks use `vis_everystate.check` with one worker, deadlock checks on, diagrams off. Depth includes the initial state. Times are checker times, not round-trip times.

| Config | Seq bound / ring / queue / attempts | Verdict | Distinct | Generated | Depth | ms |
|---|---|---|---:|---:|---:|---:|
| `GatewayReplay.cfg` | 3 / 2 / 2 / 1 | PASS | 6,553 | 13,471 | 14 | 51.412 |
| `GatewayReplay.adversarial.cfg` | 4 / 2 / 1 / 2 | PASS | 1,719,000 | 5,221,598 | 22 | 14,979.454 |
| Base with `FairSpec` and `StableDrain` | 3 / 2 / 2 / 1 | PASS | 6,553 | 13,471 | 14 | 48.474 |
| `MissingRace` | 3 / 2 / 2 / 2 | PASS | 7 | 11 | 7 | 1.588 |

Each mutant and fault case uses a seq bound of 3, ring and queue bounds of 2, and up to two attempts. Each mutant removes one guard.

| Mutant suffix | Intended invariant that fails | Trace | Distinct | Generated | Depth | ms |
|---|---|---|---:|---:|---:|---:|
| `CheckRetained` | `NoRetiredRead` | Capture row 1, fail a new write, then read the retired row. | 6,719 | 15,411 | 7 | 50.398 |
| `CheckCanonical` | `CanonicalBeforePublication` | Publish an invalid payload and put it at seq 1. | 8 | 28 | 2 | 1.967 |
| `CheckMonotonic` | `StrictWrites` | Deliver seq 1, then accept the same frame at the writer again. | 28,578 | 70,528 | 8 | 122.884 |
| `SignalFloor` | `CapturedFloorReported` | Resolve cursor 0 with row 1 retained. Fail the write of row 2. Capture the cleared ring and go live without the gap at 2. | 7 | 10 | 7 | 1.437 |

The cases below are in `faults/`.

| Case suffix | Intended invariant that fails | Trace | Distinct | Generated | Depth | ms |
|---|---|---|---:|---:|---:|---:|
| `AtomicCut` | `NoSilentHole` | Capture an empty plan, publish before registration, then go live. | 11,839 | 23,980 | 7 | 51.863 |
| `SignalGap` | `NoSilentHole` | Capture row 1, fail to load its body, drop the plan without a gap, then go live. | 6,735 | 15,459 | 7 | 45.867 |

## Assumptions

- The stress retry is a check at the writer. It is not a claim that atomic capture puts the same event in the replay plan and the queue.
- `StableDrain` applies after the last bounded append. It assumes weak fairness for ready, page load, page write, live cutover and queue drain. It also assumes weak fairness for a pending repair marker. It allows a disconnect. The safety checks do not assume fairness.
- A client applies `subscription.ready` and honors an explicit gap. TUI cursor handling is in `apps/vis-tui/src/com/blockether/vis/tui/client.clj:2270–2285`. This model does not check client redraw or transcript repair.
- Canonicalization rejects colliding keys before append. The model checks sequence and routing, not all JSON values or later per-client transforms. It treats an oversized frame as an elision at the same cursor. A body read failure is distinct from invalid input.
- `GatewayJournal` owns cursor reuse after restart and the foreign journal. This model does not prove that the local sequence survives a crash or that a durable terminal can always be replayed. It does not cover session deletion, multiple feeds on a socket, or polling.

Run `bin/check-tla --only GatewayReplay` from the Vis root to check the listed configs. The isolated checks below used `vis_everystate.check`. Run `.venv/bin/python -c 'from vis_everystate import check; import sys; v=check(sys.argv[1]); print(v.headline); print(chr(10).join(v.story))' /absolute/path/GatewayReplay.tla`. Use `check(path)` for the base, mutant, or fault case, and `check(path, config=cfg_path)` for the adversarial config. For `MissingRace`, set `Stress = TRUE` in the base config and replace `NEXT Next` with `NEXT MissingRace`. For `StableDrain`, replace `INIT Init` and `NEXT Next` in the base config with `SPECIFICATION FairSpec`, then add `PROPERTY StableDrain`.
