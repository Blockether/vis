# Gateway fleet event fan-out

## Current code

Paths start at `src/com/blockether/vis/internal/gateway/`.

| Action | Source | Rule |
|---|---|---|
| `Attach`, `Ready` | `server.clj:1080-1090,1124-1133` | Register the fleet feed before sending ready. A client can read the fleet again after ready. There is no fleet replay. |
| `Publish`, `SinkThrows` | `state.clj:1608-1622` | Stamp an event and offer it to each captured sink. A sink exception removes that sink, not the other sinks. |
| `Offer`, `CloseReturns` | `server.clj:111-117,727-748,1102-1116` | Use a bounded queue. If offer fails, mark the connection dead, unsubscribe, close the stream, and offer a wake marker. The marker unparks a writer that waits in `.poll`. When the queue is full, the offer of the marker fails, but then the writer has queued work and reads `dead?` before its next poll. A close that runs while the writer writes can fail; the publisher ignores the error and does not wait. |
| `Write` | `server.clj:750-765,1118-1138` | The writer consumes a connection's FIFO only after ready. A writer can make no progress while the other one continues. |

## Bounds and results

Two fleet connections, three events, and two event slots per connection in the base and one in the blocking-close profile (1,024 in code). One publisher completes its fan-out before the next publish. Sinks can join during fan-out. Socket output, cleanup and cursor replay are separate; `GatewayReplay` checks the replay-to-live cut for one session. This model does not prove order across concurrent fleet publishers, network delivery, or writer progress. The base assumes that overflow close returns at once.

`GatewayFleetFanOut.cfg` passes for 1,665 states. It checks `TypeOK`, `ReadyHasSubscription`, `OverflowCloses`, `FaultKeepsPeers`, `FifoWrites`, and `AppenderDoesNotWaitForSocket`.

`GatewayFleetFanOut.adversarial.cfg` fails `AppenderDoesNotWaitForSocket`. A client stops reading. The next event fills its queue; another offer fails. The publisher then calls `close!` inline and can wait for stream close before it offers to the next sink. In particular a compressed stream finishes the gzip member during close (`server.clj:703-714,727-748`; `state.clj:1617-1620`). The model permits close to return later. It does not claim that every stream blocks.

| Mutant | Failed property | Trace |
|---|---|---|
| `ReadyFirst` | `ReadyHasSubscription` | The server sends ready before it attaches the fleet sink. |

The cases below are in `faults/`.

| Case | Failed property | Trace |
|---|---|---|
| `KeepFullSink` | `OverflowCloses` | A full queue discards the next event without closing the stream. |
| `AbortOnFault` | `FaultKeepsPeers` | A sink throws and the publisher skips its sibling. |
| `WriteNewest` | `FifoWrites` | Queue two events, then deliver the newer event before the older one. |

Run `bin/check-tla --only GatewayFleetFanOut` from the Vis root.
