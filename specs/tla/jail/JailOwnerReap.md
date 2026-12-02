# Jail owner recovery

The normal and I/O fault configs pass with successful native enumeration. The current code requires a durable owner
record before confined launch. It does not admit a macOS child before the owner
mark is visible and the parent check passes.

## Code map

Engine paths start at `src/com/blockether/vis/internal`. Java paths start at
`src/java/com/blockether/vis/jail`. The native source is standalone `vis-jail`
at `585b202`, as pinned in `resources/vis-jail/release.edn`.

| Model step | Code |
| --- | --- |
| Write the record before caching the owner. A failed write does not admit a confined launch. | `sandbox/jail.clj:254–273,727–743` |
| Start a gateway sweep. A claim failure aborts that sweep; the gateway can log the failure and continue. A later confined spawn retries the claim and requires success before it can create a socket directory. | `gateway/server.clj:2926–2934`; `sandbox/jail.clj:318–334,727–733` |
| Compare PID and start time. Skip the current owner, live owners and unknown owners. | `sandbox/jail.clj:242–252,318–334` |
| Create the socket directory before native spawn. Delete it on spawn failure or from the exit callback. | `Jail.java:198–215`; `SocketDirectory.java:108–149` |
| Fork, install the Seatbelt mark, check the parent, report ready | `visjail.c:284–288,337–348,374–396` |
| Match a marked process, stop it, check again, then kill it | `Jail.java:390–411`; `visjail.c:545–606` |
| Skip an unreadable root record. Sweep a readable root and keep the record unless no matching socket entry stays. An I/O error when listing the root also keeps the record. | `sandbox/jail.clj:287–316`; `SocketDirectory.java:190–229` |
| Sweep on shutdown without removing the current owner record | `gateway/server.clj:3013–3021`; `sandbox/jail.clj:336–345` |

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
  scan to return without seeing a marked child. Other limits include signal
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

`JailOwnerReap.enumeration.cfg` fails `NoLostDiscovery` as expected (11,452
states before the witness). After an owner dies, the native scan can return
with no match when enumeration yields no room or allocation fails
(`vis-jail@585b202:visjail.c:560–572,603–606`). The socket sweep can finish.
The host checks the socket root, not whether a marked child remains, before
unlinking the record (`sandbox/jail.clj:292–315`). The checker reaches a
marked child with no remaining directory and no owner record. This witness
requires a native enumeration fault. It was not reproduced in a live process.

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

`NoOwnerRecordGuard` bypasses the prerequisite for a child to use the owner record. It does not change the write (`sandbox/jail.clj:727–733`).
