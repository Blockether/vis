# Gateway event journal

## Current code

Paths start at `src/com/blockether/vis/internal/gateway/`.

| Action | Source | Rule |
|---|---|---|
| `Stage`, `CloseStage`, `PublishStage` | `journal.clj:920-923,965-975,993-1009` | Write the replacement to a temporary file. Close it before an atomic move publishes it. A size rotation keeps the first complete line. A new turn replaces it. |
| `Sample`, `OpenImage`, `ConfirmImage` | `journal.clj:730-743,1275-1282` | Read the file identity before and after open. Retry on a later poll if the identities differ. A replacement after that check does not change the open file. |
| `Drain` | `journal.clj:1283-1328` | Test generation, head, and shrink before checking the byte count at the selected offset. Rewind to 0 for a changed head. Skip a retained head only if the reader previously consumed it. Consume only through LF. |
| `Regrow` | `journal.clj:977-1009,1283-1295` | A later append can grow the replacement past the old offset before the first drain of the new generation. |
| `Trim`, `AppendRow` | `journal.clj:713-728,977-991` | Find the last LF and remove any suffix before appending. A JSON object with no LF is still incomplete. |
| `Timeout`, `Receipt` | `journal.clj:993-1009,1039-1044,1093-1113` | A writer confirms success after close and publication. A timeout does not cancel the write. A receipt is not an fsync. |
| `Reserve`, `LocalPublish`, `Restart` | `journal.clj:1134-1154,1330-1374`; `state.clj:1185-1194,1295-1333` | Commit a sequence range under a disk lock before an event uses it. Read the stored floor and complete lines on restart. A transient event can skip the journal, but it does not skip sequence reservation. |
| `ClaimReap`, `RecoverLocal` | `journal.clj:1156-1173,1428-1456,1467-1488`; `state.clj:1368-1375` | Claim orphan recovery once per watcher process. Try to write a synthetic terminal and deliver it locally. A local delivery gets a new sequence, not the producer's sequence. |

## Equal-length replacement

The old counterexample used a length-first test after in-place truncation. Neither step matches the current code. In `journal.clj:965-975`, another process cannot see the replacement until the writer closes and publishes it. If the reader opens the old generation, it can read that generation; if publication races its open, the identity check can defer the poll. If it opens the new generation, `journal.clj:1283-1295` picks the new offset before comparing the offset with the length. A new head makes the reader start at 0. A size rotation can keep the head and the same byte length, but its changed generation makes the reader start just after the retained head. The replacement can be read before the writer delivers its receipt.

## Bounds and results

One `SessionId`, one producer, one watcher, one replacement with at most one later append, or one orphan append, and at most three complete rows in an image. Each row uses one offset unit. The cap test uses bytes in code; the size profiles start above that cap. The watcher can open, validate, and drain between write steps. File identities are distinct in the two generations. The model keeps the file image from open; it does not model concurrent changes within an open file, overlapping writers, or a failure of the atomic move. The model includes a process exit, not power loss. A read records the generation it opened; a later generation can be read on a new poll. There is no fairness or eventual delivery claim.

| Config | Profiles | Result |
|---|---|---|
| `GatewayJournal.cfg` | First publication, orphan recovery, shorter size rotation, new head with growth past the old offset | Exhaustive pass, 599 states |
| `GatewayJournal.adversarial.cfg` | Equal length with a changed head, equal length with a retained head, restart cursor, torn suffix | Exhaustive pass, 724 states |

The restart trace reserves through 8 in the model (100,000 values per range in code, `journal.clj:910-912`). Recovery then assigns a sequence above the client cursor. `GatewayReplay` owns the replay cut and assumes the terminal is retained in this trace.

| Mutant | Failed property | Trace |
|---|---|---|
| `ClaimReap` | `OneLocalReap` | After a queue offer fails, claim the same orphan again in one process. |
| `FenceRead` | `ReadMatchesGeneration` | Sample the old generation, open the new file, and accept it under the old identity. |
| `LengthFirst` | `DetectEqualLengthRewrite` | Return no bytes on length equality before checking for rotation. |
| `PublishBeforeClose` | `ClosedBeforePublish` | Replace the path while the temporary file is still open. |
| `ReserveFirst` | `NoSilentCursorReuse` | Publish without committing a range. After restart the terminal reuses the client cursor. |
| `TrackHead` | `NoSkipChangedHead` | After the replacement grows past the old offset, skip its new head on rewind. |
| `TrimSuffix` | `RecoveredTerminalIsParseable` | Add the recovery row without removing a suffix; the new terminal is not a separate JSON line. |
| `UseGeneration` | `NoSizeRotationHole` | Keep the old offset when size rotation leaves the same length and the same head. |
| `WaitClose` | `ReceiptAfterClose` | Send a success receipt while the replacement file is still open. |
| `WaitPublish` | `ReceiptAfterPublish` | Close the replacement and send a success receipt before the atomic move. |

The cases below are in `faults/`.

| Case | Failed property | Trace |
|---|---|---|
| `DedupRows` | `NoDuplicateStart` | Rewind to 0 when a shorter rotation keeps a head that the reader already consumed. |
| `Resequence` | `LocalOrder` | Deliver a terminal using its absent source sequence as 0. |
| `CheckWhole` | `NoPartialDelivery` | Deliver a JSON row that has no final LF. |

## PROPOSAL: one shared orphan claim

The process-local CAS does not provide a shared claim. `GatewayJournal.proposal.cfg` checks a separate two-watcher profile in which the first commit claims and writes the terminal in one action. It passes exhaustively (8 states). The `faults/GatewayJournal_SharedClaim.cfg` case removes the shared-state check, so both watchers can observe and then commit. It fails `POneSharedReap`. The proposal does not choose the storage primitive or change either current-code config.

From the Vis root, run `bin/check-tla --only GatewayJournal` for this model or `bin/check-tla --only server/` for the server models.
