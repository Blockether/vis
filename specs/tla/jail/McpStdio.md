# MCP stdio pool and process ownership

This model describes the current Vis code. It makes no implementation change.

## Code map

The paths in this table are under `src/com/blockether/vis/internal/`.

| Model action | Code | Effect |
| --- | --- | --- |
| `ReadSpec`, `ReadSlot`, `CheckExisting`, `ReturnExisting`, `Drop("ensure")`, `ResumeLookup` | `foundation/mcp/core.clj:414–430,455–461,602–629` | Read the config and the entry separately. Check the saved entry. Return it without checking again, or drop the entry now at the key. After close, retry with the original requested spec. |
| `Begin`, `Handshake`, `FailHandshake`, `ChooseLegacy`, `RetryLegacy` | `foundation/mcp/core.clj:443–488`; `foundation/mcp/client.clj:854–880,1628–1653,1662–1726` | Spawn and negotiate the protocol. Prelist errors do not stop publication. If the discovery probe loses its transport, the close returns before a legacy retry can spawn. |
| `CheckAccept`, `CheckWinner`, `Publish`, `ReturnConnected` | `foundation/mcp/core.clj:461–501,612–629,872–876`; `foundation/mcp/client.clj:848–852` | Hold the monitor across the predicate, winner check, and pool write. The process and reader can change liveness during the check. Release the monitor, close the losers, and return the chosen handle without a new check. |
| `Edit`, `Kill`, `Drop("operator")`, `BeginEmptyClear`, `FinishEmptyClear` | `foundation/mcp/core.clj:715–726,982–1016,1032–1062,1136–1167,1188–1205` | Publish config or kill state before disconnect. Session clear reads the keys before it removes the in-memory specs. |
| `ObserveInvalid`, `Drop("health")` | `foundation/mcp/core.clj:414–430,593–599,648–675` | Reconcile saves an invalid-entry decision. Detach later finds the entry now at the key. |
| `BeginClose`, `CloseStdin`, `FinishClose`, `Exit` | `foundation/mcp/client.clj:776–799,848–852,2025–2033` | Use the captured handle outside the lock. Set the closed flag, close stdin, and run stop and wait. Child exit is independent of the close return. |
| `MarkEOF`, `CloseRead`, `ScanPending`, `RemoveEOF`, `OfferEOF`, `FinishSweep` | `foundation/mcp/client.clj:703–706,825–842` | Set the closed flag, close the read side, walk pending IDs, remove a matching ID, and offer the error. A caller can register or finish while the reader is in this sequence. |
| `CheckOpen`, `Register`, `Emit`, `Flush`, `WriteError`, `RemoveReply`, `OfferReply`, `Poll`, `Cleanup` | `foundation/mcp/client.clj:594–614,696–742,813–820` | Check before the pending-map put. Writing bytes and completing flush are separate. A reader removes a pending ID before it offers a reply. The caller takes the inbox result or times out, then cleans up the pending map. |

## Bounds and assumptions

- One gateway, one name, and one selected pool key per run. `Scoped = FALSE` selects the shared daemon key. `Scoped = TRUE` selects one session-owned key. A session definition wins over the global name even when its entry is absent (`core.clj:576–591`). The model does not check two routed keys at once. The daemon brake does not apply to a session key.
- Two child generations with no reuse, two non-null spec values, one saved direct ensure lookup, one saved reconcile decision, and one publication in progress. One request ID per child in each wire trace. Requests on different children can have the same protocol ID. Each reader uses only its child's map.
- Profiles limit the schedules without combining unrelated faults. `life` checks overlapping handshakes, retry, and health/ensure detach; `edit` makes one config change or removal; `stop` checks one kill or an empty session clear. Pool profiles track handles and treat EOF as the closed flag, with no tool request. `wire` checks one request on one child. `handoff` allows one edit after the first request enters its wait, then a second child with a separate request. This covers old-child EOF during replacement without a full product of config and wire schedules.
- `ManagedLaunch` passes nil policy. It uses the library process path with no new confinement, confined `OwnerRecord`, or socket directory (`client.clj:867–871`, `sandbox/jail.clj:677–708`). `JailOwnerReap` owns process identity, tree cleanup, and OS handles. `JailArtifact` owns the process-wide `JailGeneration`. `JailEgress` owns confinement and proxy behavior. A captured handle cannot act on a different child.
- `Handshake` abstracts discovery, initialization, and prelist. Exit before publication includes exit during or after prelist. The model omits JSON-RPC parsing, HTTP/SSE, cancellation, input callbacks, config-cache freshness, config ABA, and a full session-key scan. The clear test uses only an in-memory definition and an empty key snapshot. The request peer makes a reply only after bytes have been emitted; the model does not check unsolicited or malformed frames. The weakly consistent pending walk has at most one key to see.
- `EOFDone` assumes the reader progresses through `.close` and the pending walk once it has marked EOF (`WF_vars(Drain(g))`). It does not assert that process exit or close triggers EOF, or that a blocked descriptor will close. `WaitDone` assumes that after a normal write and flush, the finite poll completes (`WF_vars(Poll(g))`). It does not cover blocked writes or interactive input. Removing either assumption makes only the corresponding isolated check fail. There is no fairness assumption for process exit, replacement, or a reply.
- `CheckedPublication`, `CheckedWinner`, and `CheckRefusesClosed` check sampled guards, not freshness when a caller uses a handle. `OutcomeFromInbox` checks the source of a delivered result; it does not assert that every registered call gets a result instead of a timeout. `Done` stops exploration when no action remains within the bounds.

## Findings and checked traces

1. **Stale reconcile or stale direct ensure can close a replacement.** `g1` was healthy when published. It exits, and reconcile or direct ensure reads `g1` and saves an invalid decision. A second handshake installs `g2`. The old detach removes `g2`, then closes the handle it just captured. The checks fail independently on `NoStaleDrop` and `NoStaleEnsure` (`core.clj:414–430,455–458,489–495,655–663`).
2. **A caller can miss the EOF sweep and time out.** The caller passes the open check. The reader marks EOF, closes stdout, and finishes an empty sweep. The caller registers, emits bytes to still-open stdin, flushes, and polls an empty inbox. `NoLateWait` fails at the wait and `NoLateTimeout` fails at the timeout. Neither shows an unbounded wait (`client.clj:594–614,709–742,813–842`).
3. **Publication and return can hand out a dead client.** A child dies after the handshake, for example during prelist. The dead candidate is published and returned without a liveness check (`OnlyLivePublish`; synthetic return trace). A fresh candidate can also die after publication but before return (`LiveAtReturn`), and a cached client can die after `CheckExisting` but before `ReturnExisting`. A winner can be alive at `CheckWinner` and dead at `Publish` (`LiveAtAdoption`); the monitor does not lock the child or reader (`core.clj:455–457,461–501`; `client.clj:839–852`).
4. **An empty session clear can miss a connection.** Clear takes an empty snapshot. An in-memory handshake reads the old spec and publishes a live client. Clear removes the spec, but the live child remains in the pool. `NoConnectionAfterEmptyClear` and `NoLiveChildAfterEmptyClear` both fail. The session health scan only drops dead entries (`core.clj:614–620,662–663,715–730`).
5. **Old config can publish and a new caller can take the wrong spec.** The old handshake passes `CheckAccept`; the new spec is saved while disconnect waits for the monitor. The old handshake can publish (`NoPublishAfterConfigChange`). In a separate trace, the new lookup sees the empty slot and starts before the old publication. The new handshake matches the new config but adopts the live old connection (`NoWrongAdoption`). It closes its own child, then returns the wrong handle (`CorrectSpecAtReturn`). A later disconnect can repair the pool, not the handle already returned (`core.clj:255–274,455–461,489–501,621–629,1001–1015`).

Nine synthetic conformance traces passed. In addition to the fault schedules above, they cover reply removal and offer before flush; EOF removal and offer before the first write; old-child EOF settling only the old wait while the new caller gets its own reply; and close returning before the legacy retry starts. These are traces through the model, not observations from a live gateway.

## Results

`McpStdio.cfg` checks safety over all profiles. `McpStdio.adversarial.cfg` adds `NoStaleDrop`. To repeat an isolated invariant check, set `Profiles` to the shown profile, set `Scoped` when shown, and add the invariant. For progress checks, set `Profiles = {"wire", "handoff"}`, replace `INIT` and `NEXT` with `SPECIFICATION Spec`, and add `PROPERTY EOFDone` and `PROPERTY WaitDone`. For a fairness removal, set only its constant to `FALSE` and keep only its property.

| Check | Verdict | Distinct | Generated | Depth | Time |
| --- | --- | ---: | ---: | ---: | ---: |
| `McpStdio.cfg` (shared safety) | PASS, exhaustive | 1,177,747 | 5,341,798 | 46 | 1276.0 ms |
| `McpStdio.cfg`, `Scoped = TRUE` (session safety) | PASS, exhaustive | 615,073 | 2,596,403 | 49 | 701.6 ms |
| `McpStdio.adversarial.cfg` | FAIL, `NoStaleDrop` | 58,209 | 176,276 | 18 | 75.6 ms |
| `NoStaleEnsure` (life) | FAIL, `NoStaleEnsure` | 26,418 | 91,141 | 20 | 53.7 ms |
| `NoLateWait` (wire) | FAIL, `NoLateWait` | 208 | 379 | 17 | 4.7 ms |
| `NoLateTimeout` (wire) | FAIL, `NoLateTimeout` | 242 | 445 | 18 | 5.1 ms |
| `OnlyLivePublish` (life) | FAIL, `OnlyLivePublish` | 155 | 304 | 9 | 4.2 ms |
| `NoConnectionAfterEmptyClear` (stop, scoped) | FAIL, `NoConnectionAfterEmptyClear` | 225 | 517 | 10 | 4.3 ms |
| `NoLiveChildAfterEmptyClear` (stop, scoped) | FAIL, `NoLiveChildAfterEmptyClear` | 225 | 517 | 10 | 3.7 ms |
| `NoPublishAfterConfigChange` (edit) | FAIL, `NoPublishAfterConfigChange` | 364 | 730 | 9 | 4.2 ms |
| `NoWrongAdoption` (edit) | FAIL, `NoWrongAdoption` | 20,792 | 60,261 | 16 | 39.6 ms |
| `CorrectSpecAtReturn` (edit) | FAIL, `CorrectSpecAtReturn` | 79,842 | 255,343 | 19 | 124.2 ms |
| `LiveAtAdoption` (life) | FAIL, `LiveAtAdoption` | 6,043 | 19,775 | 16 | 19.4 ms |
| `LiveAtReturn` (life) | FAIL, `LiveAtReturn` | 322 | 701 | 10 | 4.0 ms |
| Shared `wire` and `handoff`, both fairness rules | PASS, exhaustive | 105,962 | 473,560 | 46 | 523.2 ms |
| Session `wire` and `handoff`, both fairness rules | PASS, exhaustive | 27,530 | 101,360 | 49 | 138.2 ms |
| Remove reader fairness, check `EOFDone` | FAIL, `EOFDone` | 75,081 | 320,457 | 37 | 181.0 ms |
| Remove poll fairness, check `WaitDone` | FAIL, `WaitDone` | 75,081 | 320,457 | 37 | 203.5 ms |
| `McpStdio_Accept` mutant | FAIL, `CheckedPublication` | 555 | 1,068 | 9 | 5.2 ms |
| `McpStdio_Closed` mutant | FAIL, `CheckRefusesClosed` | 2,901 | 6,655 | 11 | 13.2 ms |
| `McpStdio_WinnerLive` mutant | FAIL, `CheckedWinner` | 23,916 | 69,898 | 16 | 44.4 ms |

Failed rows show the state count up to the verdict. The mutants fail at the intended check points: a rejected predicate followed by publication, a closed transport admitted at the open check, and a winner adopted after a dead liveness sample. None failed on parsing or deadlock. No check reported `INCOMPLETE`.

Use `vis_everystate.check(path, config=...)` for a cfg. Each mutant imports the same model with exactly one guard disabled by its cfg. The module loader does not find the parent directory from `mutants/`. Copy the model and the mutant `.tla` and `.cfg` into one directory in `$TMPDIR`, then check the mutant path.

## PROPOSAL (not modeled or implemented)

- Detach on an observed handle, not on the key alone. Remove session eligibility before taking the clear snapshot; serialize eligibility changes with publication.
- Check the winner's spec and the new candidate's liveness before choosing a handle. Define failure at first use if the chosen transport dies after the check. Do not promise that liveness holds after a sample.
- Make registration and closing use one rule: a request that passes admission is either visible to the reader's drain or fails without waiting for a peer reply.
