# MCP stdio pool and process ownership

A delayed health or ensure observation does not detach a replacement. The
current code compares the observed entry with the current entry while it
holds the publication monitor.

## Code map

The paths below start at `src/com/blockether/vis/internal`. `core.clj` and
`client.clj` are in `foundation/mcp`.

| Model action | Code |
| --- | --- |
| `ObserveInvalid`, `Drop("health")` | `core.clj:419–432,664–679`. Reconcile passes the observed entry. Detach tests its identity while it holds the monitor. |
| `ReadSpec`, `ReadSlot`, `CheckExisting`, `Drop("ensure")`, `ReturnExisting`, `ResumeLookup` | `core.clj:419–426,455–467,629–645`. The pool read can precede the monitor. Recheck eligibility and entry identity under the monitor for detach or reuse. Close outside the monitor. |
| `Begin`, `Handshake`, `FailHandshake`, `ChooseLegacy`, `RetryLegacy` | `core.clj:469–498`; `client.clj:874–900,1648–1673,1724–1746`. A handshake and prelist complete before the publication decision. The model includes closing the first process before a legacy retry. |
| `CheckAccept`, `CheckWinner`, `Publish`, `ReturnConnected` | `core.clj:499–517`. Check eligibility, winner spec and winner liveness. Check candidate liveness if no winner qualifies. After closing the losers, recheck eligibility, identity and liveness before return. |
| `Edit`, `Kill`, `Drop("operator")` | `core.clj:629–645,1223–1227`. Config and kill checks determine eligibility. An operator can detach by key. |
| `Clear`, `SnapshotClearKeys`, `FinishSplitClear` | `core.clj:419–426,731–742`. Remove the in-memory session spec, get the keys, and detach the current entry for each key under one pool monitor. Close afterward. |
| `BeginClose`, `CloseStdin`, `FinishClose`, `Exit` | `client.clj:797–823,868–872`. Use the captured process outside the pool monitor. Explicit close drains pending requests before it closes stdin or stops the process. It does not wait for EOF. |
| `MarkEOF`, `ScanPending`, `RemoveEOF`, `OfferEOF`, `FinishSweep` | `client.clj:703–708,846–862`. Close admission before draining the pending map. The model uses one drain for explicit close and EOF. It does not model two concurrent drains. EOF is not necessary to start the explicit drain. |
| `CheckOpen`, `ReadReply`, `RemoveReply`, `OfferReply`, `Emit`, `Flush`, `Poll`, `Cleanup` | `client.clj:696–763,834–841`. Check closed state and register under the pending monitor. Bytes can arrive before flush returns. The reader must claim a pending entry before it can offer a result. |

## Bounds and assumptions

- One gateway, one name and one selected pool at a time. The shared and
  session configs check the two kinds of key separately. The session clear
  fixture has one in-memory spec and no local definition of the same name.
- Two process generations with no reuse, two spec values, one direct lookup,
  one saved reconcile observation and one active publication. A generation
  represents entry identity. `ManagedLaunch` passes nil policy
  (`client.clj:887–891`). `JailOwnerReap` owns process identity, and
  `JailArtifact` owns the provider lifetime.
- `life` checks connection reuse and replacement; `edit` makes one config
  change; `stop` checks a kill or session clear; `wire` checks one request;
  `handoff` also allows one edit and a second process. Each wire generation
  uses its own pending map and one request. The model excludes JSON parsing,
  HTTP, interactive input, cancellation and config ABA.
- An offer has one owner. A finite poll can still time out before a reply or
  EOF offer. `NoLateWait` rules out a pending request that entered its wait
  after it missed a completed drain. It does not promise a response or bound
  the elapsed time. The model keeps its optional fairness rules, but the
  runner configs check safety, not progress properties.
- Code can observe child exit after a liveness sample. The checks apply at
  publication or return checks, not at a caller's first use.
- The eligibility read and the managed config write and delete take the same
  pool monitor (`core.clj:499–507,1016–1034,1067–1083`). The model permits
  `Edit` between `CheckAccept` and `Publish`, and uses a separate action to
  detach the old entry. The managed code does not permit this order. It updates
  the config and detaches the old entry under the same monitor.
  `NoPublishAfterConfigChange` and `LiveAtAdoption` are stronger checks, not
  requirements of these configs.

## EveryState checks

Run `bin/check-tla --only McpStdio` from Vis. The shared configs pass
exhaustively (472,967 distinct states each). The scoped config also passes
exhaustively (191,962 distinct states). The configs check `TypeOK`,
`PoolOwnsSettled`, `CheckedPublication`, `CheckedWinner`, `CheckRefusesClosed`,
`OneDeliveryOwner` and `OutcomeFromInbox`. The adversarial and scoped configs
also check `NoStaleDrop`, `NoStaleEnsure`, `OnlyLivePublish`, `NoWrongAdoption`,
`LiveAtReturn`, `LiveAtExistingReturn`, `DrainBeforeExplicitStop` and
`NoLateWait`. The scoped config adds `NoConnectionAfterClear`.

The stale-drop witness is now a negative check. Each small mutation module
extends the live model with one guard disabled. The two return mutants remove
only liveness at their respective checks; eligibility and identity remain.
`ClearMonitor` removes the monitor. It keeps spec removal, a key snapshot,
and detach by key in that order. A publication after an empty snapshot can
leave a connection in the pool. `StopBeforeDrain` lets explicit stop start
before the drain completes. No product test was run.

**WITNESS:** The `close-reply` and `close-drain` configs use the current code,
not a mutation. Each expects a failure to show that one claim order is possible.

| Config suffix | Expected failed invariant | Claim order |
| --- | --- | --- |
| `close-reply` | `NoReplyWinsCloseRace` | The reader removes the pending entry first. The drain cannot offer an error for that entry. |
| `close-drain` | `NoDrainWinsCloseRace` | The drain removes the pending entry first. The reader cannot offer the reply. |

Explicit close calls the drain before it stops the process
(`client.clj:868–870`). The drain closes admission and then gets the keys
(`client.clj:703–708`). The reader continues to call `receive!` without a
closed-state check (`client.clj:846–860`). After the drain sees the key and
the reader has parsed the reply, both can call `pending.remove`
(`client.clj:696–708`). Only the first remove gets the inbox. The passing
configs still check `OneDeliveryOwner` and `DrainBeforeExplicitStop`.

| Mutant suffix | Expected failed invariant |
| --- | --- |
| `Accept` | `CheckedPublication` |
| `CandidateLive` | `OnlyLivePublish` |
| `ClearMonitor` | `NoConnectionAfterClear` |
| `Closed` | `CheckRefusesClosed` |
| `EnsureIdentity` | `NoStaleEnsure` |
| `ExistingReturn` | `LiveAtExistingReturn` |
| `FreshReturn` | `LiveAtReturn` |
| `HealthIdentity` | `NoStaleDrop` |
| `PendingMonitor` | `NoLateWait` |
| `StopBeforeDrain` | `DrainBeforeExplicitStop` |
| `WinnerLive` | `CheckedWinner` |
| `WinnerSpec` | `NoWrongAdoption` |
