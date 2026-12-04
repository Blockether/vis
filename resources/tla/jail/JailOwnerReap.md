# Jail owner recovery

The model checks successful native enumeration and errors from incomplete scans.
Vis requires a durable owner record before confined launch. It does not admit
a macOS child before the owner mark is visible and the parent check passes.

## Code map

Engine paths start at `src/com/blockether/vis/internal`. Java paths start at
`src/java/com/blockether/vis/jail`. The native source references below are for `vis-jail` at `585b202`,
as pinned in `resources/vis-jail/release.json`. The enumeration config also
models the proposed native error return.

| Model step | Code |
| --- | --- |
| Write the record before caching the owner. A failed write does not admit a confined launch. | `sandbox/jail.clj:255–274,724–737` |
| Start a gateway sweep. A claim failure aborts that sweep; the gateway can log the failure and continue. A later confined spawn retries the claim and requires success before it can create a socket directory. | `gateway/server.clj:3027–3034`; `sandbox/jail.clj:322–338,724–737` |
| Compare PID and start time. Skip the current owner, live owners and unknown owners. | `sandbox/jail.clj:243–253,322–338` |
| Create the socket directory before native spawn. Delete it on spawn failure or from the exit callback. | `Jail.java:198–215`; `SocketDirectory.java:108–149` |
| Fork, install the Seatbelt mark, check the parent, report ready | `visjail.c:284–288,337–348,374–396` |
| Match a marked process, stop it, check again, then kill it | `Jail.java:390–411`; `visjail.c:545–606` |
| Throw on a negative native result, before the socket sweep. | `Jail.java:390–411` |
| Skip an unreadable root record. For a readable record, keep it and continue on a scan error. Delete it only if the scan returns normally and no matching socket entry stays. | `sandbox/jail.clj:288–338`; `SocketDirectory.java:190–229` |
| Sweep on shutdown without removing the current owner record | `gateway/server.clj:3114–3123`; `sandbox/jail.clj:340–347` |

## State and limits

- Three host incarnations and two PIDs. Host 3 gets host 1's PID with a
  different start time and only sweeps. Hosts 1 and 2 can overlap and each
  can create one confined child and one socket directory.
- `preReady` and `markedPending` separate fork and mark from admission. A
  child may still install the mark after owner death. It cannot run user
  code: the parent check fails. `NoLostDiscovery` counts admitted children
  and socket directories, not a transient pre-ready mark that cannot admit
  a child. A child already admitted can outlive its owner and needs recovery.
- A startup snapshots the records and checks each once. Two sweeps can
  overlap. Owner death loses the scan cursor, not the record. The fault
  config allows claim write failure, unavailable start metadata, owner file
  read failure, socket deletion failure, timeout and record unlink failure.
  A timed-out helper can still finish. The model tests a readable non-default
  root and an unreadable record, not all errors when listing directories.
- The model uses a stable child PID and a compatible owner mark and socket
  prefix across the two providers. The enumeration config permits the native
  scan to report an incomplete enumeration before it finds a marked child.
  The pinned `vis-jail` v0.1.0 can still return a count for an incomplete scan
  (`visjail.c:560–572,603–606`). The production gap remains until a new
  `vis-jail` release and a pin update. Other limits include signal
  delivery failures other than child exit, descendant creation,
  or process ID reuse for a child. Runtime compatibility across distinct
  releases, Linux, Windows, OS behavior and power loss were not tested.
- Safety only. A later sweep need not occur. A gateway does not recheck an
  owner it classified as live during the same startup.

## EveryState checks

Run `bin/check-tla --only JailOwnerReap` from Vis. The normal config passes
exhaustively (114,227 distinct states). The fault config passes exhaustively
(2,176,078 distinct states). Both check `TypeOK`, `NoLiveOwnerReap`
(including `NoLiveOwnerChildKill`), `NoSkipOrphanOnReuse`, `NoLostDiscovery`,
`NoReadyWithoutMark`, and `SweepBeforeUnlink`.

`JailOwnerReap.enumeration.cfg` passes exhaustively (201,135 distinct states).
An incomplete scan reports an error. The host keeps the record for a later
scan and continues with the next owner. A successful scan with a clear socket root permits
record deletion.

`JailOwnerReap.enumeration-unsafe.cfg` treats the error as success and fails
`NoLostDiscovery` as expected (11,452 states before the witness). The witness
requires a native enumeration fault.

The earlier late-mark, failed-write, unreadable-root, and incomplete-socket
witnesses are now negative checks. `DeleteBeforeSweep` checks ordering with
`SweepBeforeUnlink`: keeping the independent clean-socket guard can preserve
`NoLostDiscovery` even when the code does not wait for the sweep.

| Mutant suffix | Expected failed invariant |
| --- | --- |
| `DeleteBeforeSweep` | `SweepBeforeUnlink` |
| `NoOwnerRecordGuard` | `NoLostDiscovery` |
| `NoParentCheck` | `NoLostDiscovery` |
| `PidOnly` | `NoSkipOrphanOnReuse` |
| `ReadyBeforeMark` | `NoReadyWithoutMark` |
| `ReapLiveOwner` | `NoLiveOwnerReap` |
| `UnclearedSockets` | `NoLostDiscovery` |
| `UnknownOwner` | `NoLiveOwnerReap` |
| `UnreadableRoot` | `NoLostDiscovery` |

`NoOwnerRecordGuard` bypasses the prerequisite for a child to use the owner record. It does not change the write (`sandbox/jail.clj:724–737`).
