# Session SSE frame bounds

## Promise

The gateway sends at most 1 MiB per SSE frame. If it cannot send a body, it sends a repair marker that keeps the routing fields. A fleet frame never provides an SSE resume ID. A client must be able to read a valid frame at the byte limit, even if a network read ends inside a line.

## Current code

| Rule | Source |
|---|---|
| The session-frame stamp sets `session_id`, `seq` and `type`. A ready frame has `cursor`. The elision envelope keeps the original routing fields and reason. | `packages/vis-contract/src/com/blockether/vis/contract/gateway.clj:389–408,429–440`; `packages/vis-contract/resources/vis-contract/schema/gateway.json:6480–6483,6723–6753,6826–6846,13339–13376` |
| Before publish, the state loop makes the payload canonical. The SSE writer serializes that shape to UTF-8 and checks the limit on the complete encoded frame. | `src/com/blockether/vis/internal/gateway/state.clj:1283–1333`; `packages/vis-contract/src/com/blockether/vis/contract/wire.clj:108–116,123–129`; `src/com/blockether/vis/internal/gateway/server/transport/sse.clj:8–46` |
| Skip the SSE `id:` on fleet frames. If ordinary encoding exceeds the cap, encode `event.elided`. If the frame is already a marker, keep it. Drop optional `view_id` and `turn_id` if needed. | `src/com/blockether/vis/internal/gateway/server/transport/sse.clj:48–66`; `src/com/blockether/vis/internal/gateway/state.clj:1608–1622,1651–1664` |
| TUI reads UTF-8 lines and Companion accumulates decoded chunks. Both parse complete data. They do not use the SDK byte counter. | `apps/vis-tui/src/com/blockether/vis/tui/client.clj:2002–2041`; `apps/vis-companion/src/lib/gateway.ts:731–775` |
| SDK buffers a line across reads. Every `_append` call adds one byte to the size, even if the appended bytes do not end at a line break. | `packages/vis-agent/src/blockether/vis/_backend/gateway.py:67,211–262` |

## Bounds and results

One canonical LF-delimited frame. It represents an ordinary `session.title_updated`, `subscription.ready`, or an existing `event.elided`. The size is one byte below the cap, equal to the cap, or one byte above it. A large optional reference can also make the first marker too large. A reduced marker has a fixed small size in the model. Required routing fields are small. The model checks frame decoding, not later payload handling or repair. The fleet case models the actual title update, which can carry `SessionId` despite its separate sequence.

`ContractFrame.cfg` passed exhaustively (135 states). It checks `BoundedWrites`, `FleetHasNoResumeId`, `PreserveElisionReason`, `RoutingSurvivesElision`, and `BoundedFrameReadable` with no network cut inside a line. `ContractFrame.adversarial.cfg` adds up to two such cuts. The current SDK fails `BoundedFrameReadable`.

### Baseline defect: a valid frame depends on the network cuts

Send a canonical title frame whose full UTF-8 encoding is 1,048,576 bytes. Split one read inside the `data:` line. `feed` adds the partial line through `_append` at `gateway.py:254–256`, then adds the rest of the line at `:226–232`. Both calls charge a line break at `:258–262`. The extra charge takes the SDK above the cap. The gateway limit allows that same frame (`sse.clj:16–46`). A direct check of the SDK reader gave one decoded event with one read, and `event frame exceeds 1 MiB` with two reads split at byte 524,288. A 1,048,575-byte frame decoded in both cases.

**PROPOSAL:** Charge only bytes received. Charge the LF when the parser consumes it, not when it saves part of a line.

| Mutant | Failed invariant | Trace |
|---|---|---|
| `ByteLimit` | `BoundedWrites` | A frame of 1 MiB plus one byte goes out unchanged. |
| `FleetId` | `FleetHasNoResumeId` | A fleet title update gets an SSE `id:`. |
| `KeepMarker` | `PreserveElisionReason` | A large replay-gap marker is replaced by a frame-size marker. |

Run `bin/check-tla --only contract/` from the Vis root.
