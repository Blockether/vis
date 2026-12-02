# CouncilLeaderWake

**The model passes.** A stop keeps a root session idle until the person starts a turn, also
after a gateway restart. Each of the three mutants breaks the property that its guard keeps.

The model found one defect. The registry held the stop mark only in memory, so a restarted
gateway let Council wake a stopped leader again. Now `stopped?` reads the status of the
latest turn from the store when the registry has no mark. The mutant `ForgetOnRestart` is the
code before this change. The test `council-wake-after-a-stop-test` in
`test/com/blockether/vis/internal/gateway/state_test.clj` checks the same case.

## Code map

Paths are relative to `src/com/blockether/vis/internal/`.

| Model step | Code |
|---|---|
| `Stopped`, `Eligible` | `gateway/state.clj`: `stopped?`, `council-wake-eligible?`. |
| `UserStart` | `gateway/state.clj`: `submit-turn!`. Each turn start calls `release-held-wakes!`. |
| `End(e)` | `gateway/state.clj`: `finish-turn!` calls `note-rate-limit!` and `note-stop!`. |
| `Ping` | `council/core.clj`: `dispatch-wake!`, `wake-recipient!`; `gateway/state.clj`: `council-wake!`, `hold-wake!`. A refused entry loses its dispatch mark (`persistance/sqlite/core.clj`: `db-council-skip-wake!`) and stays in its thread. |
| `Release` | `gateway/state.clj`: `release-held-wakes!`, `wake-held!`, `restore-held-wakes!`. |
| `Restart` | The registry and the rate limit hold are in memory. The store keeps the turn status and the held marks (`persistance/sqlite/core.clj`: `db-council-held`). |

## Properties

- `NoWakeAfterStop`: Council does not start a turn of a session whose latest turn a stop ended.
- `NoRefuseLive`: an idle session that no stop ended takes a ping. It starts a turn, or the
  rate limit hold keeps the entry.

## Mutants

| Mutant | Removed guard | Broken property |
|---|---|---|
| `ForgetOnRestart` | The store check after a restart | `NoWakeAfterStop` |
| `NoStopCheck` | The stop check in `council-wake-eligible?` | `NoWakeAfterStop` |
| `KeepStop` | `note-stop!` clears the mark at a later end | `NoRefuseLive` |

## Limits

- A managed subagent follows its team rule (`session/agents.clj`: `wake-allowed?`). The
  `CouncilChildTurn` model covers it.
- The end of a turn writes the notes and the stored status before the registry shows the
  session idle. A crash between the store write and the registry note is not modeled.
- Bounds: 3 person turns, 3 pings, 2 restarts.
