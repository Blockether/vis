# Shell and PTY handles

## Result

The baseline passes for the core shell properties. The adversarial check finds a PTY shutdown race in today's code. Both configurations use the same transitions. The adversarial configuration checks that the set reset does not lose an open client. It does not add a fault to the model.

## State and code

Paths in this table are relative to `src/com/blockether/vis/internal/`.

| State or action | Code |
| --- | --- |
| One `SessionId` and one named alias, with an owner and a new generation for each process | `foundation/shell.clj:1045,1061–1085,1736–1796,1856–1876` |
| Re-issue only for the same origin, command, and working directory; no re-issue while stopping | `foundation/shell.clj:1111–1146,1817–1837` |
| Named attach, token-bound reads and sends; an open log request keeps its captured generation path | `foundation/shell.clj:1750–1753,1829–1837,2169–2193,2248–2287,2488–2501` |
| SDK cancel requests a Task interrupt; a deadline can wait for the alias lock; stop checks the exit atom | `task.clj:355–379`, `foundation/shell.clj:1320–1347,1656–1671,1797–1803,2498–2499` |
| OS exit does not retire the alias. The pump drains, waits, then retires the captured entry under the alias lock. The old Task row stays live until settlement publishes it. A successor can start before that publication. | `foundation/pty.clj:43–82`, `foundation/shell.clj:1300–1317,1363–1378,1673–1700`, `task.clj:133–177` |
| Native spawn, bridge start, Task registration, and alias publication are separate steps. The bridge can accept before the shell is visible. | `foundation/shell.clj:1747–1796`, `foundation/pty_bridge.clj:175–214` |
| PTY bridge accept, registration, detach, and stop; the bridge is optional | `foundation/pty_bridge.clj:169–222,285–305` |
| The managed spawn retains scratch. The `Process.onExit` callback releases it. | `foundation/shell.clj:544–553`, `sandbox/jail.clj:688–714`, `paths.clj:603–611` |
| Idle eviction releases the environment lease, not the child lease. A live Task blocks eviction. Other worker children can stay alive. | `loop/environment.clj:403–410,1425–1463`, `task.clj:94–95`, `python/worker.clj:892–915` |

## Recheck 2: bridge gaps

### Shutdown: the client can be lost before the listener closes

`Spawn → StartBridge → RegisterTask → Publish → RequestCancel → BeginAccept → RunStop → CloseSnapshot → CloseClient → Accept → RegisterClient → ResetClientSet`.

1. The accept thread passes the `running` check and waits in `.accept` (`foundation/pty_bridge.clj:204–212`). The stop callback clears `running` while it holds the alias lock (`foundation/shell.clj:1326–1335`, `foundation/pty_bridge.clj:216–217`).
2. Shutdown takes the client snapshot and closes the sockets in it (`foundation/pty_bridge.clj:218–219`). The listener is still open. `.accept` returns and `on-client` adds the socket to `clients` without the alias lock (`foundation/pty_bridge.clj:175–199`).
3. Shutdown resets `clients` (`foundation/pty_bridge.clj:220`). That reset drops the new entry but does not close its socket. `NoClientLostAtReset` fails at this step, before shutdown closes the listener (`:221`). The client can stay open until the client disconnects or its reader ends. Natural retirement calls the same bridge stop (`foundation/shell.clj:1688–1693`).

The earlier witness is still reachable: `ResetClientSet → Accept → CloseListener → RegisterClient`. It fails `ClosedBridgeHasNoClient` and `NoRegistrationAfterClose` in separate checks. Neither witness shows that an old socket can control a successor process.

### Startup: the client can register before Task or alias publication

`Spawn → StartBridge → BeginAccept → Accept → RegisterClient` reaches a registered client before `RegisterTask` or `Publish`. The bridge starts its accept thread before `register-process!` and before the registry write (`foundation/pty_bridge.clj:175–214`, `foundation/shell.clj:1760–1790`). The check of `NoClientBeforeTask` is a reachability witness, not a product requirement and not a new defect. The start retains the alias lock; the bridge accept thread does not use it.

**PROPOSAL (not modeled):** Use the same lock for client admission and the shutdown snapshot. Close a socket that arrives after shutdown starts instead of registering it. A check of `running` alone leaves a gap before registration. No implementation change is part of this model.

## Bounds and assumptions

- One session, one explicit alias, two sequential process generations, two origins, one pending log read, one bridge client per generation, and one other worker child. Command and working directory equality are one Boolean. The process behind a generation keeps its own handles. Pipes use the same lifetime model as PTYs; a failed bridge has no listener.
- An alias can be reused only after the old registry entry loses its destroy handle. This can be later than OS exit. Late deadline callbacks can cross that boundary. The old and the new Task rows can both be live when a successor starts. The old row still blocks eviction until settlement. In this named path, a pump cannot retire a successor: the old pump retires the alias before it is reusable. The model includes the identity check but does not invent an alias-removal path to make this guard reachable in isolation.
- `JailOwnerReap`: a managed launch gives a stable `Process` identity and true exit notification. The model does not assert that process exit means all detached descendants are gone. It does not require the kill request to succeed or bound the pump drain time.
- `JailArtifact`: the jail library remains loaded for the life of the host. There is no per-shell artifact release. `JailEgress`: the per-call proxy token is separate from the scratch lease (`foundation/shell.clj:1369–1378,2615–2626`). `WorkerLifecycle`: a worker child that does not own a live Task can survive eviction.
- The model does not check generated IDs, host restart or deletion, filesystem log cleanup, SDK Task storage and sweep, or interactive access to the owner's local socket by OS identity. It assumes the session environment protects the active turn while it submits a spawn. The pre-publication failure paths are not checked beyond the native spawn failure releasing its own scratch lease. The older blocking adoption helper is not the public named path: public `run` and `background` both call `start-shell!` (`foundation/shell.clj:2358–2363,2444–2459`).
- The bridge model separates the `running` reset, client snapshot, close of the sampled socket, client set reset, and listener close. It distinguishes a registered open socket from an open socket lost from the set. With one client per generation, the model does not check ordering among several client closes. Client replay, listener setup internals, and path unlink failures are outside the model.
- No fairness or liveness claim. Stuttering represents a caller or process that does no more work. This model checks safety even if the exit callback or pump never runs. No live PTY integration test was run.

## Check results

Standalone `vis-everystate` with the repository `.venv/bin/python` and `workers=1`. For each check marked “extra,” append that invariant to the baseline configuration text and pass the text as `config`. Distinct, generated, and depth are the checker counts. Only the baseline exhausts its state space. Failure counts are at the first counterexample. Times are checker time in milliseconds.

| Configuration | Verdict or violated invariant | Distinct | Generated | Depth | ms |
| --- | --- | ---: | ---: | ---: | ---: |
| `ShellPtyHandles.cfg` | **PASS** | 2,212,388 | 22,037,343 | 40 | 66036.937 |
| `ShellPtyHandles.adversarial.cfg` | **FAIL**, `NoClientLostAtReset` (code finding) | 5,121 | 32,152 | 13 | 79.800 |
| `ClosedBridgeHasNoClient` (extra) | **FAIL**, `ClosedBridgeHasNoClient` | 8,576 | 55,831 | 14 | 129.023 |
| `NoRegistrationAfterClose` (extra) | **FAIL**, `NoRegistrationAfterClose` | 8,576 | 55,831 | 14 | 130.067 |
| `NoClientBeforeTask` (extra) | **FAIL**, `NoClientBeforeTask` (reachability witness) | 95 | 279 | 6 | 2.630 |
| `Origin` | **FAIL**, `OriginBound` | 68 | 177 | 6 | 2.277 |
| `Token` | **FAIL**, `TokenBound` | 2,729 | 16,749 | 12 | 40.368 |
| `StopGeneration` | **FAIL**, `StopOwnGeneration` | 4,545 | 27,422 | 13 | 67.712 |
| `Replace` | **FAIL**, `LiveOwnsAlias` | 1,041 | 6,933 | 9 | 15.422 |
| `Scratch` | **FAIL**, `ScratchWhileAlive` | 9 | 10 | 3 | 1.741 |
| `LogPath` | **FAIL**, `ReadOwnLog` | 790 | 5,173 | 10 | 14.892 |
| `Work` | **FAIL**, `ReissueMatchesWork` | 67 | 142 | 6 | 2.490 |
| `EvictTask` | **FAIL**, `CacheRetainsNamedTask` | 71 | 180 | 6 | 2.254 |
| `EarlyEvict` | **FAIL**, `CacheRetainsNamedTask` | 262 | 1,422 | 8 | 5.316 |
| `DetachKill` | **FAIL**, `DetachKeepsProcess` | 179 | 816 | 7 | 3.886 |
| `EvictKill` | **FAIL**, `EvictionKeepsChildren` | 4 | 4 | 2 | 1.706 |

The eight guard mutants remove a check or its guarded branch. In order, the witnesses are: a foreign operation; a generation 1 token on generation 2; a late generation 1 deadline on generation 2; a second process before retirement; early release of a live process lease; a generation 1 reader after generation 2 opens the same path, before generation 2 is published; a re-issue for different work; and eviction during a live Task.

Three other mutants check the cross-review changes. `EarlyEvict` checks the process phase in place of the Task row. It fails on `Spawn → Exit → Retire → Evict`, before `SettleTask`. `DetachKill` adds a process exit to detach. `EvictKill` makes eviction end the other worker child. The last two mutants change the effect instead of removing a guard, because detach and eviction do not have a kill branch in the baseline.
