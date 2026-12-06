# Session SSE frame bounds

## Promise

The gateway sends at most 1 MiB per SSE frame. If it cannot send a body, it sends a repair marker that keeps the routing fields. A fleet frame never provides an SSE resume ID. A client must be able to read a valid frame at the byte limit, even if a network read ends inside a line.

## Current code

| Rule | Source |
|---|---|
| The session-frame stamp sets `session_id`, `seq` and `type`. A ready frame has `cursor`. The elision envelope keeps the original routing fields and reason. | `packages/vis-contract/src/com/blockether/vis/contract/gateway.clj:397–416,437–448`; `packages/vis-contract/resources/vis-contract/schema/gateway.json:13124–13149,13227–13247,19792–19821` |
| Before publish, the state loop makes the payload canonical. The SSE writer serializes that shape to UTF-8 and checks the schema limit on the complete encoded frame. | `src/com/blockether/vis/internal/gateway/state.clj:1283–1333`; `packages/vis-contract/src/com/blockether/vis/contract/wire.clj:108–116,123–129`; `src/com/blockether/vis/internal/gateway/server/transport/sse.clj:8–46`; `packages/vis-contract/resources/vis-contract/schema/gateway.json:9071` |
| Skip the SSE `id:` on fleet frames. If ordinary encoding exceeds the cap, encode `event.elided`. If the frame is already a marker, keep it. Drop optional `view_id` and `turn_id` if needed. | `src/com/blockether/vis/internal/gateway/server/transport/sse.clj:48–66` |
| The TUI buffers partial UTF-8 bytes and parses a complete event at a blank line. Companion accumulates decoded chunks before it parses data. | `apps/vis-tui-rs/crates/vis-tui-wire/src/events.rs` (`Frames::push`, `parses_comments_mixed_newlines_and_multiline_json`); `apps/vis-companion/src/lib/gateway.ts:747–792` |
| SDK buffers a line across reads. It counts the bytes it appends and adds one for each line break it reads. | `vis-python-runtime:sdk/src/blockether/vis/_backend/gateway.py:68,212–263` |

## Bounds and results

One canonical LF-delimited frame. It represents an ordinary `session.title_updated`, `subscription.ready`, or an existing `event.elided`. The size is one byte below the cap, equal to the cap, or one byte above it. A large optional reference can also make the first marker too large. A reduced marker has a fixed small size in the model. Required routing fields are small. The model checks frame decoding, not later payload handling or repair. The fleet case models the actual title update, which can carry `SessionId` despite its separate sequence.

`ContractFrame.cfg` passed exhaustively (135 states). It checks `BoundedWrites`, `FleetHasNoResumeId`, `PreserveElisionReason`, `RoutingSurvivesElision`, and `BoundedFrameReadable` with no network cut inside a line. `ContractFrame.adversarial.cfg` adds up to two such cuts and passes exhaustively (405 states). The SDK used to charge a line break at each cut. The limit test splits the byte stream inside an ASCII line, a UTF-8 character, and before the last LF.

| Mutant | Failed invariant | Trace |
|---|---|---|
| `ByteLimit` | `BoundedWrites` | A frame of 1 MiB plus one byte goes out unchanged. |
| `FleetId` | `FleetHasNoResumeId` | A fleet title update gets an SSE `id:`. |
| `KeepMarker` | `PreserveElisionReason` | A large replay-gap marker is replaced by a frame-size marker. |

Run `bin/check-tla --only contract/` from the Vis root.
