# Gateway restart drain

## Current code

Paths start at `src/com/blockether/vis/internal/gateway/`.

| Action | Source | Rule |
|---|---|---|
| `StartDrain`, `Park` | `server.clj:1435-1460,2692-2707`; `state.clj:5820-5869,6151,8331-8382` | Mark the gateway draining and give the active turn a chance to park. |
| `SubmitLate`, `Receipt` | `state.clj:506-571,6903-6919,7005-7009,7129-7153`; `server/turns.clj:199-230` | Queue new normal work. If the queue write fails during drain, remove the new turn and its idempotency key before answering HTTP 503. A successful write permits HTTP 202. |
| `CloseListener`, `OldExit`, `StartSuccessor` | `server.clj:2759-2775,2649-2658` | Release the listener before the old process exits. The successor restores after startup. |
| `AttemptParked`, `RestoreQueued` | `state.clj:7485-7524,7717-7783` | Wait for the owner's process to exit before restoring its rows. Try parked rows before queued rows. A failed park resume does not prevent queue restore. |

## Bounds and results

Two `SessionId` values, one parked turn with a successful park write, and one late request, sent to an otherwise idle session. One successor. Restore order covers the single pass over both eligible rows from the same owner. The parked resume can fail, without modeling why. No second crash, machine loss, queue restore write failure, or forced stop is modeled. No claim of eventual restore follows from these safety checks.

`GatewayRestartDrain.cfg` passes for 25 states. It checks `TypeOK`, `NoStartDuringDrain`, `NoRestoreFromLiveOwner`, `ParkedBeforeQueued`, and `AcceptedSurvivesExit`.

`GatewayRestartDrain.adversarial.cfg` passes for 23 states. The queue write fails and the submitter gets HTTP 503, not an acceptance receipt.

`GatewayRestartDrain.pre-fix.cfg` fails `AcceptedSurvivesExit`. Without rejection on a write error, the old server answers HTTP 202 and the successor cannot restore the lost request.

| Mutant | Failed property | Trace |
|---|---|---|
| `IgnoreDrain` | `NoStartDuringDrain` | The old server starts a late request in an idle session. |
| `IgnoreOwner` | `NoRestoreFromLiveOwner` | The successor takes a parked row before the old process exits. |
| `QueueFirst` | `ParkedBeforeQueued` | The successor loads the late queue before it attempts to resume the parked turn. |

Run `bin/check-tla --only GatewayRestartDrain` from the Vis root.
