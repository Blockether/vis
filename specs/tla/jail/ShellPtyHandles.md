# Shell and PTY handles

The normal and adversarial configs pass. The PTY bridge takes its socket
snapshot and closes admission in one operation.

## State and code

Paths in this table are relative to `src/com/blockether/vis/internal/`.

| State or action | Code |
| --- | --- |
| One `SessionId` and one named alias, with an owner and a new generation for each process | `foundation/shell.clj:1045,1061–1085,1736–1796,1856–1876` |
| Re-issue only for the same origin, command, and working directory; no re-issue while stopping | `foundation/shell.clj:1111–1146,1817–1837` |
| Named attach, token-bound reads and sends; an open log request keeps its captured generation path | `foundation/shell.clj:1750–1753,1829–1837,2169–2193,2248–2287,2488–2501` |
| SDK cancel requests a Task interrupt; a deadline can wait for the alias lock; stop checks the exit atom | `task.clj:384–425`, `foundation/shell.clj:1320–1347,1656–1671,1797–1803,2498–2499` |
| OS exit does not retire the alias. The pump drains, waits, then retires the captured entry under the alias lock. The old Task row stays live until settlement publishes it. A successor can start before that publication. | `foundation/pty.clj:43–82`, `foundation/shell.clj:1300–1317,1363–1378,1673–1700`, `task.clj:149–196` |
| Native spawn, bridge start, Task registration, and alias publication are separate steps. The bridge can accept before the shell is visible. | `foundation/shell.clj:1747–1796`, `foundation/pty_bridge.clj:160–230` |
| PTY bridge accept, registration, detach, and stop; the bridge is optional | `foundation/pty_bridge.clj:167–224,299–310` |
| The managed spawn retains scratch. The `Process.onExit` callback releases it. | `foundation/shell.clj:544–553`, `sandbox/jail.clj:711–743`, `paths.clj:613–621` |
| Idle eviction releases the environment lease, not the child lease. A live Task blocks eviction. Other worker children can stay alive. | `loop/environment.clj:415–416,1563–1571`; `python/worker.clj:999–1013` |

## Bridge shutdown

`reset-vals!` replaces the client set with `nil` and returns the old set
(`foundation/pty_bridge.clj:218–223`). A concurrent accept can still return a
socket. If it registers before the reset, the snapshot contains it. If it
registers after the reset, the swap refuses it and the accept loop closes it
(`:205–213`). The listener closes after the captured sockets. The old witness
required a separate set reset and is now the `SplitSnapshot` mutation.

The bridge can accept before Task or alias publication. Its accept thread
starts at `foundation/pty_bridge.clj:224`; the shell calls it before Task
registration and alias publication (`foundation/shell.clj:1760–1796`).
`NoClientBeforeTask` describes this reachability check, not a safety requirement.
If startup throws after a successful bind, the bridge closes the listener
and removes its socket file before it returns the error
(`foundation/pty_bridge.clj:226–230`).

## Bounds and assumptions

- One session, one explicit alias, two sequential process generations, two origins, one pending log read, one bridge client per generation, and one other worker child. Command and working directory equality are one Boolean. The process behind a generation keeps its own handles. Pipes use the same lifetime model as PTYs; a failed bridge has no listener.
- An alias can be reused only after the old registry entry loses its destroy handle. This can be later than OS exit. Late deadline callbacks can cross that boundary. The old and the new Task rows can both be live when a successor starts. The old row still blocks eviction until settlement. In this named path, a pump cannot retire a successor: the old pump retires the alias before it is reusable. The model includes the identity check but does not invent an alias-removal path to make this guard reachable in isolation.
- `JailOwnerReap`: a managed launch gives a stable `Process` identity and true exit notification. The model does not assert that process exit means all detached descendants are gone. It does not require the kill request to succeed or bound the pump drain time.
- `JailArtifact`: the jail library remains loaded for the life of the host. There is no per-shell artifact release. `JailEgress`: the per-call proxy token is separate from the scratch lease (`foundation/shell.clj:1369–1378,2615–2626`). `WorkerLifecycle`: a worker child that does not own a live Task can survive eviction.
- The model does not check generated IDs, host restart or deletion, filesystem log cleanup, SDK Task storage and sweep, or interactive access to the owner's local socket by OS identity. It assumes the session environment protects the active turn while it submits a spawn. The pre-publication failure paths are not checked beyond the native spawn failure releasing its own scratch lease. The older blocking adoption helper is not the public named path: public `run` and `background` both call `start-shell!` (`foundation/shell.clj:2358–2363,2444–2459`).
- The bridge model combines admission close and snapshot. It separates the close of the sampled socket from the close of the listener. It distinguishes a registered open socket from an open socket lost from the set. With one client per generation, the model does not check ordering among several client closes. Client replay, listener setup internals, and path unlink failures are outside the model.
- No fairness or liveness claim. Stuttering represents a caller or process that does no more work. This model checks safety even if the exit callback or pump never runs. No live PTY integration test was run.

## EveryState checks

Run `bin/check-tla --only ShellPtyHandles` from Vis. Both configs pass
exhaustively (881,972 distinct states each). The normal config checks `TypeOK`
and the core invariants in the table. The adversarial config also checks
`NoClientLostAtReset`, `NoRegistrationAfterClose`, and `ClosedBridgeHasNoClient`.

`faults/ShellPtyHandles_EarlyEvict.cfg` checks the process phase in place of the Task
row. `faults/ShellPtyHandles_DetachKill.cfg` adds a kill effect with no matching code
branch. These are alternate-policy and effect tests, not guard mutants.
`EvictKill` selects a policy that kills children on eviction. `OpenAdmission`
permits a socket after admission has closed.

| Mutant suffix | Expected failed invariant |
| --- | --- |
| `EvictTask` | `CacheRetainsNamedTask` |
| `OpenAdmission` | `NoRegistrationAfterClose` |
| `Origin` | `OriginBound` |
| `Replace` | `LiveOwnsAlias` |
| `Scratch` | `ScratchWhileAlive` |
| `StopGeneration` | `StopOwnGeneration` |
| `Token` | `TokenBound` |
| `Work` | `ReissueMatchesWork` |

The cases below are in `faults/`.

| Case suffix | Expected failed invariant |
| --- | --- |
| `LogPath` | `ReadOwnLog` |
| `SplitSnapshot` | `NoClientLostAtReset` |
| `EvictKill` | `EvictionKeepsChildren` |
