# Gateway daemon discovery

## Current code

Paths start at `src/com/blockether/vis/internal/gateway/`.

| Action | Source | Rule |
|---|---|---|
| `FirstRead`, `AttachOrWait` | `discovery.clj:222-229,583-595,689-728`; `client.clj:377-387,450-459`; `server.clj:1294-1309` | A fresh entry needs a live PID and an authenticated health reply. A live registry owner or a live boot owner prevents another launch. The client does not retire a child that is still starting. |
| `Claim`, `SelectLaunch`, `Launch`, `RecoveryDone`, `WaitExpires`, `ReadReady` | `discovery.clj:529-554,575-590,599-636,702-766` | Take the spawn lock. Read the boot record before reading the registry again. Record the PID of a new child before waiting. At the hard deadline, release the lock. The boot record prevents another launch until that child registers or exits. |
| `Register` | `server.clj:2495-2513,2645-2651`; `discovery.clj:176-194,233-240` | Check for a foreign owner before opening the listener. Publish the registry entry before deleting the boot record for that PID. |
| `ReleaseOld`, `RemoveOldEntry`, `DeregisterOld` | `server.clj:2712-2717,2759-2775`; `discovery.clj:203-218,242-246` | Release the listener before deleting the entry. A stop captures the server state before teardown. A concurrent stop that also captured it can reach cleanup after the next daemon registers. Delete only the entry with this process's PID. |

## Bounds and results

One canonical database, two spawners, one old daemon, and one shared listening address. A PID is not reused. Only detached starts that report a PID are counted. The model assumes the spawner records this PID before releasing the lock. It does not cover a failed boot record write or a spawner crash before the write. Bind and registration form one action; this does not prove a singleton across explicit starts or across different ports. Only the discovery health reply is represented. Per-request authentication (`client.clj:240-253,1253-1276`; `server.clj:1572-1645`) and the client's cached-entry path are out of scope. A failed recheck can end in timeout; this model does not check retry progress.

`GatewayDiscovery.cfg` passes for 119 states. It checks `TypeOK`, `OneBoot`, `NoLaunchOverLiveRegistry`, and `SuccessorKeepsEntry`.

`GatewayDiscovery.adversarial.cfg` passes for 143 states with a child that can stay alive past the wait deadline.

`GatewayDiscovery.pre-fix.cfg` disables the boot owner check. It fails `OneBoot`: the next client finds no live registry entry and starts a second child. This trace shows two live launches, not two listening daemons.

`GatewayDiscovery.registration-race.cfg` also disables the boot owner check. It fails `NoLaunchOverLiveRegistry`: after the second client reads an empty registry, the first child can register before the second client calls `spawn`.

| Mutant | Failed property | Trace |
|---|---|---|
| `NoSpawnLock` | `OneBoot` | Two clients see an empty registry and both launch. |
| `NoRegistryRecheck` | `NoLaunchOverLiveRegistry` | Both read a miss. The first registers and releases the lock. The second launches rather than attaching. |
| `NoOwnerCheck` | `SuccessorKeepsEntry` | A late stop removes the new daemon's entry. |

Run `bin/check-tla --only GatewayDiscovery` from the Vis root.
