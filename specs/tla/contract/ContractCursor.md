# Session cursor hand-off

## Promise

A resumed client gets the retained suffix in order without duplicates. An ahead cursor is reset by the ready echo. A fleet frame or an event for another session must not advance the session's cursor. A client must not mark an event as delivered if a preceding event in the same suffix was not delivered.

## Current code

| Rule | Source |
|---|---|
| `Open`: resolve an ahead cursor to the running turn's start cursor or to the current high-water if idle. Keep a valid resume cursor. Capture replay and register the live sink under one lock. | `src/com/blockether/vis/internal/gateway/server.clj:803–850,1023–1030`; `src/com/blockether/vis/internal/gateway/state.clj:1476–1517,1739–1769` |
| `Echo`, `FinishControl`, `Receive`: write ready before the replay. Write an explicit gap after an ahead cursor, when the replay plan has a floor. The writer sends only session frames after its last cursor. Ready or elided frames can carry an explicit reset cursor. | `src/com/blockether/vis/internal/gateway/server.clj:1011–1019,1033–1054`; `packages/vis-contract/src/com/blockether/vis/contract/gateway.clj:399–408,429–440`; `packages/vis-contract/resources/vis-contract/schema/gateway.json:13339–13376` |
| TUI applies a reset only for a reset event with a numeric cursor. A ready frame has no `seq`, so if the reset does not apply the cursor stays the same. The mux reconnect reads that cursor for the next request. | `apps/vis-tui/src/com/blockether/vis/tui/client.clj:2270–2285,2305–2313,2341–2365,2367–2386` |
| SDK rejects another `SessionId` first. It applies a ready or explicit elision cursor, drops old normal frames, and accepts a replay marker at the same cursor. The next request carries the cursor. | `packages/vis-agent/src/blockether/vis/_backend/_streams.py:149–168`; `packages/vis-agent/src/blockether/vis/_backend/_routes.py:1718–1725`; `packages/vis-agent/src/blockether/vis/_backend/gateway.py:628–633` |
| Companion uses the ready cursor or the max of the normal sequences. Fleet sequence does not move the session cursor. It calls the event handler before the normal cursor update, but catches a throw and can keep reading. | `apps/vis-companion/src/lib/gateway.ts:2042–2061,6924–6935,6970–7009` |

## Bounds and results

One watched `SessionId`, three ordered events, and at most two attempts. The source supplies a retained suffix. `GatewayReplay` checks that server boundary. The rewind starts with cursor 4 and a running turn that starts at event 1. The server echoes cursor 0 and sends a gap at the same cursor. The fleet case adds an independent sequence for the watched session. The foreign-frame case adds a misrouted SDK event. Even if the session check is off, the SDK drops the event when its sequence is not greater than the cursor. Disconnect can occur between events. Successful callbacks, valid frame contents, and a live session are assumed in the main case. The model does not check callback effects, cursor persistence across a client process restart, missing replay bodies, repair reads, or frames omitted by settled replay. It checks safety, not a time bound for delivery.

`ContractCursor.cfg` passed exhaustively (259 states). It checks `ReadyEchoApplied`, `FleetCursorIsolated`, `ForeignSessionRejected`, `AcknowledgedPrefix`, and `CompleteReplay`. The last check requires the full suffix only if the receiver has processed all frames in the attempt. `ContractCursor.adversarial.cfg` permits one Companion callback to throw. It fails `AcknowledgedPrefix`.

### Baseline defect: Companion can skip the event whose callback threw

Start at cursor 0. Read event 1. The callback throws before the update at `gateway.ts:6983–6998`. The catch at `:7007–7009` keeps the attempt open. Event 2 succeeds and records cursor 2. If the connection now drops, the next request asks for events after 2 (`:6924–6935`). The server does not send event 1 again. The delivery-before-update guard covers one callback, but not the gap that its failure leaves before a later success.

**PROPOSAL:** On an ordinary event handler failure, stop that attempt before a later event advances the affected session's cursor. Resume from the last successful event, or request a repair if the failed handler can leave partial effects.

| Mutant | Failed invariant | Trace |
|---|---|---|
| `FleetScope` | `FleetCursorIsolated` | A higher fleet sequence advances the Companion session cursor. |
| `SessionCheck` | `ForeignSessionRejected` | SDK accepts a frame for a different `SessionId`. |

The cases below are in `faults/`.

| Case | Failed invariant | Trace |
|---|---|---|
| `ReadyReset` | `ReadyEchoApplied` | TUI keeps the old high cursor when the gateway echoes 0. |

Run `bin/check-tla --only contract/` from the Vis root.
