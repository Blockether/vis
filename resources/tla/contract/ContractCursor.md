# Session cursor hand-off

## Promise

A resumed client gets the retained suffix in order. If a callback fails, the frame is not acknowledged. A retry can repeat an effect that the callback did before it failed. An ahead cursor is reset by the ready echo. A fleet frame or an event for another session must not advance the session's cursor. A client must not mark an event as delivered if a preceding event in the same suffix was not delivered.

## Current code

| Rule | Source |
|---|---|
| `Open`: resolve an ahead cursor to the running turn's start cursor or to the current high-water if idle. Keep a valid resume cursor. Capture replay and register the live sink under one lock. | `src/com/blockether/vis/internal/gateway/server.clj:803–850,1023–1030`; `src/com/blockether/vis/internal/gateway/state.clj:1488–1543,1745–1781` |
| `Echo`, `FinishControl`, `Receive`: write ready before the replay. Write an explicit gap after an ahead cursor, when the replay plan has a floor. The writer sends only session frames after its last cursor. Ready or elided frames can carry an explicit reset cursor. | `src/com/blockether/vis/internal/gateway/server.clj:1011–1019,1033–1054`; `packages/vis-contract/src/com/blockether/vis/contract/gateway.clj:407–416,437–448`; `packages/vis-contract/resources/vis-contract/schema/gateway.json:13227–13247,19792–19821,19822–19834` |
| The TUI reconnects with the last acknowledged cursor for that session. An elision blocks resume until repair. The engine mux updates only after its sinks return. | `apps/vis-tui-rs/crates/vis-tui-wire/src/events/attach.rs` (`acknowledge`, `plan`); `events/attach/tests/recovery_wire.rs` (`elided_start_queue_and_terminal_are_delivered_but_pin_the_cursor`); `src/com/blockether/vis/internal/gateway/client.clj:3025–3058,3074–3130` |
| SDK rejects another `SessionId` first. It applies a ready or explicit elision cursor, drops old normal frames, and accepts a replay marker at the same cursor. The stream yields the event to the caller. It does not call consumer code or read another event until the caller asks. The next request carries the cursor. | `vis-python-runtime:sdk/src/blockether/vis/_backend/_streams.py:149–169`; `vis-python-runtime:sdk/src/blockether/vis/_backend/_routes.py:1718–1726,1769–1782,1826–1839`; `vis-python-runtime:sdk/src/blockether/vis/_backend/gateway.py:623–635` |
| Companion uses the ready cursor or the max of the normal sequences. Fleet sequence does not move the session cursor. A failed handler ends the attempt without moving the cursor. Its hub records delivery only after listeners return. | `apps/vis-companion/src/lib/gateway.ts:2058–2091,7110–7120,7140–7222`; `apps/vis-companion/src/lib/subscriptions.ts:683–715,750–763` |

## Bounds and results

One watched `SessionId`, three ordered events, and at most two attempts. The source supplies a retained suffix. `GatewayReplay` checks that server boundary. The rewind starts with cursor 4 and a running turn that starts at event 1. The server echoes cursor 0 and sends a gap at the same cursor. The fleet case adds an independent sequence for the watched session. The foreign-frame case adds a misrouted SDK event. Even if the session check is off, the SDK drops the event when its sequence is not greater than the cursor. Disconnect can occur between events. The main case assumes successful callbacks, valid frame contents, and a live session. The callback failure case covers reconnecting subscriptions and does not model a blocking client that reports the error to the caller. The model does not check callback effects, cursor persistence across a client process restart, missing replay bodies, repair reads, or frames omitted by settled replay. It checks safety, not a time bound for delivery.

`ContractCursor.cfg` passed exhaustively (259 states). It checks `ReadyEchoApplied`, `FleetCursorIsolated`, `ForeignSessionRejected`, `AcknowledgedPrefix`, and `CompleteReplay`. The last check requires the full suffix only if the receiver has processed all frames in the attempt. `ContractCursor.adversarial.cfg` permits one Companion, TUI, or engine mux callback to throw. It passes exhaustively (183 states). If another attempt is available, the client resumes from the last successful event. A failed last attempt does not claim delivery.

| Mutant | Failed invariant | Trace |
|---|---|---|
| `FleetScope` | `FleetCursorIsolated` | A higher fleet sequence advances the Companion session cursor. |
| `SessionCheck` | `ForeignSessionRejected` | SDK accepts a frame for a different `SessionId`. |

The cases below are in `faults/`.

| Case | Failed invariant | Trace |
|---|---|---|
| `ReadyReset` | `ReadyEchoApplied` | TUI keeps the old high cursor when the gateway echoes 0. |

Run `bin/check-tla --only contract/` from the Vis root.
