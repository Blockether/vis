# Gateway event journal

## Promise

A tailer accepts only complete lines and assigns foreign events a new local sequence. A confirmed append means that the writer closed the file, not that it called fsync. Journal rotation and restart must not hide a new turn or its terminal, or deliver an old start twice as if it were new. A successful orphan-terminal append must leave a terminal that another process can parse.

## Current code

Paths in this table start at `src/com/blockether/vis/internal/gateway/`.

| Model action | Source | Rule |
|---|---|---|
| `Offer`, `DropTransient`, `Timeout` | `state.clj:1282–1327`; `journal.clj:1083–1122` | Local fan-out comes first. The writer queue is bounded. A transient offer can fail. A receipt timeout does not cancel a queued write. |
| `WriteFloor` | `journal.clj:900–918,1124–1144`; `view.clj:714–721` | A local app patch can skip the journal and queue an async floor update. The file is replaced separately. |
| `BeginWrite`, `RestoreHead`, `WritePrefix`, `WriteLine` | `journal.clj:952–996` | Start of turn truncates in place. At the size cap, the writer truncates and can rewrite the same head line before it appends the new row. The writer appends at the physical file length. |
| `Close`, `Receipt` | `journal.clj:952–954,964–1020,1029–1034,1098–1103` | A successful receipt follows close. A process can die before close or before the final LF. No fsync is part of the receipt. |
| `Drain` | `journal.clj:1244–1261,1277–1343`; `state.clj:1356–1406` | Skip parsing if length equals the offset. Otherwise, rewind on a changed head or a shorter file. Consume only through LF and skip invalid JSON or own rows. The watcher stamps a foreign row with its own local seq. |
| `Restart`, `HydrateOrphan`, `RecoverLocal` | `state.clj:1173–1182,1356–1364,1454–1458,1485–1504`; `journal.clj:1147–1164,1345–1389,1425–1485` | Seed from complete lines and floor. Hydrate only an eligible unfinished turn. For a dead producer, claim the reap once per process, try to append a synthetic terminal and deliver it locally. The synthetic row has no raw `seq`. |
| `Reconnect` | `server.clj:836–849,1010–1018,1033–1054`; `state.clj:1056–1059` | A request above the high-water can reset. At equality, replay does not include that seq, and the server does not report an ahead gap. |

## Findings in today's code

1. **`DetectEqualLengthRewrite`: a turn change can be invisible to the tailer.** B tails A's start and records its end offset and head. A truncates for a new turn, then writes a new start of the same byte length before B polls. `journal.clj:1293` does nothing when length equals the old offset, before `:1295–1304` can compare the new head. The tail stays on its old turn until length changes. Different starts can have the same encoded length because their IDs and numeric fields can have the same widths.
2. **`NoSilentCursorReuse`: a reconnect at equality loses the recovered terminal.** A writes `turn.started` at 1, delivers an unjournaled app patch at 2, then dies before the async floor write. B starts its registry at 1. A first watcher triggers hydrate; B successfully appends the synthetic terminal and mirrors it at local seq 2. A later client reconnects to B at its old cursor 2. The effective cursor equals the current head; it is not ahead or below the floor. Ready and replay give no reset and do not deliver the terminal. See `view.clj:714–721`, `state.clj:1173–1182,1316–1321,1356–1364`, `journal.clj:1124–1144,1470–1485` and `server.clj:836–849,1033–1042`. If the client reconnects before reuse, its cursor is ahead and the reset can work; this trace needs the later reconnect.
3. **`RecoveredTerminalIsParseable`: the orphan append can confirm an invalid journal row.** A writes a start, then dies in the middle of the terminal JSON, before the object and LF are complete. Hydrate ignores the partial row. B appends its synthetic terminal at the physical end without first removing the old suffix. The incomplete object and the new object now share a line. Close can confirm success, but a later reader does not parse a terminal. If only LF was missing and the first JSON object was complete, Charred returns that first object instead; that case does not violate this property. See `journal.clj:986–990,1098–1103,1244–1252,1320–1342,1428–1437,1479–1483` and `packages/vis-contract/src/com/blockether/vis/contract/wire.clj:146–151`. B can still deliver its in-memory synthetic event. This finding is about the file and other readers.
4. **`NoSizeRotationHole`: a size rotation can hide a terminal.** B's offset is at the end of the start and first delta. A has also written a second delta. The terminal append reaches the size cap path, which keeps only the start and the new terminal. If the terminal's encoded length equals that first delta's, the length once again equals B's offset. The fast path skips the terminal, with no reset. Unlike finding 1, this path can keep the *same* head. See `journal.clj:974–990,1291–1304`.
5. **`NoDuplicateStart`: a shorter size rotation can deliver a duplicate start.** B has consumed the start and both deltas. A truncates and restores the head. B sees a shorter file, rewinds and delivers the retained start again. `state.clj:1357–1387,1405–1406` assigns a new local seq and writes a new running row, so an SSE seq guard cannot drop this logical duplicate. See `journal.clj:974–990,1304,1329–1342`. This can also occur if the completed replacement remains shorter than the old offset.

## Bounds and results

One `SessionId`, two processes, one bounded writer slot, up to four scheduled producer events and one synthetic terminal. The base runs `normal`, `orphan` and `regrow`. The adversarial config runs `equal`, `cursor`, `torn` and `size`. The slot combines the queue head and in-flight record; saturation is an explicit overload case, not a model of all queue slots. A clean row takes one offset unit; offset equality represents the byte-length equality in the traces above. The size cap uses more than two units. The reserved floor is 8 in the model; the code uses a margin of 100,000 (`journal.clj:891–894`). Only abstract ordering matters for the floor trace.

| Config or isolated check | Verdict | Distinct | Generated | Depth | ms |
|---|---|---:|---:|---:|---:|
| `GatewayJournal.cfg` | FAIL `DetectEqualLengthRewrite` | 169 | 416 | 11 | 4.429 |
| `GatewayJournal.adversarial.cfg` | FAIL `DetectEqualLengthRewrite` | 144 | 345 | 11 | 3.384 |
| Base, only guard invariants | PASS | 1,425 | 4,423 | 27 | 19.314 |
| Adversarial, only guard invariants | PASS | 1,204 | 3,822 | 28 | 15.584 |
| `equal` | FAIL `DetectEqualLengthRewrite` | 28 | 66 | 11 | 3.664 |
| `cursor` | FAIL `NoSilentCursorReuse` | 222 | 614 | 16 | 5.216 |
| `torn` | FAIL `RecoveredTerminalIsParseable` | 220 | 626 | 16 | 3.767 |
| `size` (terminal) | FAIL `NoSizeRotationHole` | 231 | 591 | 22 | 3.462 |
| `size` (duplicate) | FAIL `NoDuplicateStart` | 179 | 469 | 21 | 3.663 |
| Adversarial, guard invariants and `FairSpec` | PASS `WriteSettles` | 1,204 | 3,822 | 28 | 14.502 |

One worker, deadlock checks on, diagrams off. Counts in a failing check stop at the counterexample. Depth includes the initial state. `WriteSettles` only checks that a queued write leaves the writer slot. It does not prove a successful receipt or terminal delivery. Weak fairness assumes the writer starts a queued item, restores a head if necessary, writes, closes, and resolves a receipt when each step stays enabled. Safety checks use no fairness.

| Mutant suffix | Profile | Intended invariant that fails | Trace | Distinct | Generated | Depth | ms |
|---|---|---|---|---:|---:|---:|---:|
| `CheckWhole` | `torn` | `NoPartialDelivery` | Tail a JSON terminal whose LF is missing. | 36 | 80 | 10 | 3.220 |
| `Resequence` | `orphan` | `LocalOrder` | Adopt foreign seq 1 after the watcher has used local seq 4. | 9 | 14 | 5 | 2.075 |
| `TrackHead` | `regrow` | `NoSkipChangedHead` | Keep offset 1 when the new head and terminal make the file grow to length 2. Skip the new start. | 149 | 379 | 16 | 3.053 |
| `ClaimReap` | `orphan` | `OneLocalReap` | The first offer fails. Claim a second reap of the same turn in the same process. | 65 | 148 | 12 | 2.833 |
| `WaitClose` | `normal` | `ReceiptAfterClose` | Confirm a queued start after truncate but before write and close. | 9 | 13 | 4 | 2.081 |

## Baseline assumptions

- Use one writer per phase, no overlapping writers for one session. Model a tail pass whose file read is not interrupted by a writer. These bounds suffice for the findings; they do not prove safety during concurrent truncation inside a read.
- Model process death. A write that reaches the kernel may survive the writer; no claim about machine crash, filesystem loss or physical durability follows. The owner must decide if a restart promise needs fsync and directory durability.
- `SessionTurnRuntime` owns settlement and persisted turn history. The model does not prove that journal recovery agrees with the database, that an orphan reaper wins across separate processes, or that a watcher eventually reconnects. A client can repair independently from history; the findings cover missed events and false file receipts, not loss of the transcript.
- `GatewayReplay` owns ring and socket behavior once an event reaches local ingestion. Synthetic terminal delivery after timeout does not imply a later process can read it from disk.
- `NoDuplicateStart` counts only a repeated start row. A repeated delta does not violate this baseline property.

Run from `~/vis-everystate` with `PYTHONPATH=src`. Use `check(path)` for the base or a mutant, `check(path, config=cfg_path)` for adversarial. For guard-only checks use the five invariants named in the mutant table (and `TypeOK`). To isolate a finding, add just its invariant and use the single profile in the results table. For the progress check use guard-only adversarial, replace `INIT Init` and `NEXT Next` with `SPECIFICATION FairSpec`, then add `PROPERTY WriteSettles`.

A Clojure REPL probe used the contract codec with Charred 1.042. An incomplete first object cut after a comma, followed by a synthetic terminal, returned `nil`. A complete first object followed by the same terminal returned the first object. The synthetic terminal alone parsed. No full gateway tests ran.

## PROPOSAL: separate journal repair checks

`PInit` and `PNext` run seven focused profiles. They do not execute the baseline actions. The profiles cover equal-length rotation with the same or a new head, shorter rotation, a file changing A → B → A during a read, a restart after live publication, a torn suffix, and two orphan reapers.

- A replacement advances a generation even when its length and head stay the same. A tail read samples the generation and bytes; acceptance checks the same generation before it advances the offset or delivers rows. A failed check leaves the cursor unchanged for a retry. The A → B → A profile lets a read of the first A race both replacements.
- Retained logical row IDs do not change at rotation. The watcher skips rows it already delivered, even when it must read from offset 0 again.
- The producer reserves a sequence range before a live cursor can escape. On restart, the consumer starts above that range. The reconnect check assumes the recovered terminal is retained and checks the actual strict `>` filter at that boundary.
- Repair removes a torn suffix before append. In the reaper profile, a shared commit, keyed by turn, claims and appends the synthetic terminal together. A local observation is not a claim.

One session, two generations of replacement after the initial file, two bounded read attempts, one process restart, and at most two reapers. Rotation acceptance, cursor reservation, suffix repair and shared reap are separate profiles, not a proof of their composition. There is no fairness assumption or proof of retry completion. The proposal assumes an atomic generation/publish boundary and an atomic shared reap commit. It does not choose the storage primitive, prove durability on machine loss, or establish that a failed sink will receive its terminal. `RuntimeBoundary` owns the composed reconnect/capture/live cut. No current-code verdict changed.

| Check | Verdict | Distinct | Generated | Depth | ms |
|---|---|---:|---:|---:|---:|
| `PInit` / `PNext`, all seven profiles | PASS | 79 | 171 | 7 | 2.435 |
| `UseGeneration` | FAIL `PRotationDelivers`: equal-length, same-head replacement hides the terminal. | 7 | 11 | 4 | 2.275 |
| `FenceRead` | FAIL `PReadCurrent`: sample generation 0, replace it twice, accept the stale snapshot as the bytes return to A. | 9 | 15 | 5 | 2.173 |
| `DedupRows` | FAIL `PNoRepeatedRows`: a shorter replacement replays the retained start. | 7 | 11 | 4 | 2.313 |
| `ReserveFirst` | FAIL `PReconnectGetsTerminal`: publish before reserving, die, then recover at the old cursor. | 11 | 21 | 6 | 2.203 |
| `TrimSuffix` | FAIL `PRepairParses`: append and acknowledge while the torn suffix remains. | 3 | 3 | 2 | 2.053 |
| `SharedClaim` | FAIL `POneSharedReap`: two contenders observe the same dead owner, then both commit. | 9 | 20 | 5 | 2.104 |

To run the proposal, take `mutants/GatewayJournal_UseGeneration.cfg`, replace the `Profiles` line with `Profiles = {"equal-head", "new-head", "short", "aba", "restart", "torn", "reapers"}`, and pass that config text to `check` on the **unmutated** `GatewayJournal.tla`.
