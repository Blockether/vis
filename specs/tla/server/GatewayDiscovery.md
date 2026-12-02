# Gateway daemon discovery

## Current code

Paths start at `src/com/blockether/vis/internal/gateway/`.

| Action | Source | Rule |
|---|---|---|
| `FirstRead`, `AttachOrWait` | `discovery.clj:212-219,648-681`; `client.clj:377-387`; `server.clj:1294-1309` | A fresh entry needs a live PID and an authenticated health reply. A failed probe with a live PID does not permit a new launch. |
| `Claim`, `SelectLaunch`, `Launch`, `RecoveryDone`, `WaitExpires`, `ReadReady` | `discovery.clj:519-543,560-597,663-706` | Take the spawn lock and read again before deciding to launch. The decision and launch are separate steps. Keep the lock while waiting for a launched child or for a live registered daemon to recover. At the hard deadline, release the lock without terminating a child that still lives. |
| `Register` | `server.clj:2495-2507,2645-2648`; `discovery.clj:157-184,223-230` | Check for a foreign owner before opening the listener. Publish the entry when the listener is up. |
| `ReleaseOld`, `RemoveOldEntry`, `DeregisterOld` | `server.clj:2713-2715,2747-2769`; `discovery.clj:193-207,232-236` | Release the listener before deleting the entry. A stop captures the server state before teardown. A concurrent stop that also captured it can reach cleanup after the next daemon registers. Delete only the entry with this process's PID. |

## Bounds and results

One canonical database, two spawners, one old daemon, and one shared listening address. A PID is not reused. Only detached starts are counted. Bind and registration form one action; this does not prove a singleton across explicit starts or across different ports. Only the discovery health reply is represented. Per-request authentication (`client.clj:240-253,1252-1275`; `server.clj:1572-1645`) and the client's cached-entry path are out of scope. A failed recheck can end in timeout; this model does not check retry progress.

`GatewayDiscovery.cfg` passes for 119 states. It checks `TypeOK`, `OneBoot`, `NoLaunchOverLiveRegistry`, and `SuccessorKeepsEntry`.

`GatewayDiscovery.adversarial.cfg` fails `OneBoot`. The first child stays alive past the hard deadline but has not registered. Its client releases the spawn lock. The next client finds no live registry entry and can start a second child (`discovery.clj:578-597,668-706`). This trace demonstrates two live launches, not two listening daemons.

`GatewayDiscovery.registration-race.cfg` checks `NoLaunchOverLiveRegistry` without stopping at `OneBoot`. The second client takes the lock and reads the empty registry. Before it calls `spawn`, the first child binds and registers. The second client still launches from the decision it made on the earlier read (`discovery.clj:668-686`). The bind guard still applies.

| Mutant | Failed property | Trace |
|---|---|---|
| `NoSpawnLock` | `OneBoot` | Two clients see an empty registry and both launch. |
| `NoRegistryRecheck` | `NoLaunchOverLiveRegistry` | Both read a miss. The first registers and releases the lock. The second launches rather than attaching. |
| `NoOwnerCheck` | `SuccessorKeepsEntry` | A late stop removes the new daemon's entry. |

Run `bin/check-tla --only GatewayDiscovery` from the Vis root.
