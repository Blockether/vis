# Gateway restart drain

## Current code

Paths start at `src/com/blockether/vis/internal/gateway/`.

| Action | Source | Rule |
|---|---|---|
| `StartDrain`, `Park` | `server.clj:1435-1460,2692-2707`; `state.clj:2691-2714,3020-3023,3178-3179,5187-5210` | Mark the gateway draining and give the active turn a chance to park. |
| `SubmitLate`, `Receipt` | `state.clj:506-564,3836-3838,3853-3868,3980-3998`; `server/turns.clj:199-220` | Queue new normal work. Queue sync tries to write before returning, but logs a write error without returning it to the HTTP handler. |
| `CloseListener`, `OldExit`, `StartSuccessor` | `server.clj:2747-2769,2645-2657` | Release the listener before the old process exits. The successor restores after startup. |
| `AttemptParked`, `RestoreQueued` | `state.clj:4542-4560,4573-4618` | Wait for the owner's process to exit before restoring its rows. Try parked rows before queued rows. A failed park resume does not prevent queue restore. |

## Bounds and results

Two `SessionId` values, one parked turn with a successful park write, and one late request, sent to an otherwise idle session. One successor. Restore order covers the single pass over both eligible rows from the same owner. The parked resume can fail, without modeling why. No second crash, machine loss, queue restore write failure, or forced stop is modeled. No claim of eventual restore follows from these safety checks.

`GatewayRestartDrain.cfg` passes for 25 states. It checks `TypeOK`, `NoStartDuringDrain`, `NoRestoreFromLiveOwner`, `ParkedBeforeQueued`, and `AcceptedSurvivesExit`.

`GatewayRestartDrain.adversarial.cfg` fails `AcceptedSurvivesExit`. While the old server drains, the queue write fails. The server logs but still returns HTTP 202. If the process exits without a later successful queue write, the successor cannot restore that request (`state.clj:506-544,555-564,3853-3868,3980-3998`; `server/turns.clj:220`). The server log can show the error, but the submitter receives no error.

| Mutant | Failed property | Trace |
|---|---|---|
| `IgnoreDrain` | `NoStartDuringDrain` | The old server starts a late request in an idle session. |
| `IgnoreOwner` | `NoRestoreFromLiveOwner` | The successor takes a parked row before the old process exits. |
| `QueueFirst` | `ParkedBeforeQueued` | The successor loads the late queue before it attempts to resume the parked turn. |

Run `bin/check-tla --only GatewayRestartDrain` from the Vis root.
