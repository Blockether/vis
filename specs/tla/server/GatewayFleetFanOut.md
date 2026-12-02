# Gateway fleet event fan-out

## Current code

Paths start at `src/com/blockether/vis/internal/gateway/`.

| Action | Source | Rule |
|---|---|---|
| `Attach`, `Ready` | `server.clj:1066-1074,1126-1135` | Register the fleet feed before sending ready. A client can read the fleet again after ready. There is no fleet replay. |
| `Publish`, `SinkThrows` | `state.clj:1620-1634` | Stamp an event and offer it to each captured sink. A sink exception removes that sink, not the other sinks. |
| `Offer`, `CloseReturns` | `server.clj:111-117,703-714,727-750,1104-1118` | If the bounded queue is full, mark the connection dead and start cleanup on a separate thread. Cleanup removes the subscription and closes the stream. The wake marker releases a writer that waits in `.poll`. If the marker does not fit, the writer has queued work and checks the dead flag before its next poll. |
| `Write` | `server.clj:752-767,1120-1139` | The writer consumes a connection's FIFO only after ready. A writer can make no progress while the other one continues. |

## Bounds and results

Two fleet connections, three events, and two event slots per connection in the base and one in the blocking-close profile (1,024 in code). One publisher completes its fan-out before the next publish. Sinks can join during fan-out. The model treats a dead connection as detached before cleanup finishes. It does not prove order across concurrent fleet publishers, network delivery, or writer progress. `GatewayReplay` checks the replay-to-live cut for one session.

`GatewayFleetFanOut.cfg` and `GatewayFleetFanOut.adversarial.cfg` pass (1,665 and 1,533 distinct states). They check `TypeOK`, `ReadyHasSubscription`, `OverflowCloses`, `FaultKeepsPeers`, `FifoWrites`, and `AppenderDoesNotWaitForSocket`. The adversarial case lets stream close wait while the publisher continues. Closing a gzip stream can write to the socket to finish the gzip member (`server.clj:703-714`).

| Mutant | Failed property | Trace |
|---|---|---|
| `ReadyFirst` | `ReadyHasSubscription` | The server sends ready before it attaches the fleet sink. |

The cases below are in `faults/`.

| Case | Failed property | Trace |
|---|---|---|
| `InlineClose` | `AppenderDoesNotWaitForSocket` | A full queue closes the stream on the publisher thread. Backpressure can stop the publisher before it offers to the next sink. |
| `KeepFullSink` | `OverflowCloses` | A full queue discards the next event without closing the stream. |
| `AbortOnFault` | `FaultKeepsPeers` | A sink throws and the publisher skips its sibling. |
| `WriteNewest` | `FifoWrites` | Queue two events, then deliver the newer event before the older one. |

Run `bin/check-tla --only GatewayFleetFanOut` from the Vis root.
