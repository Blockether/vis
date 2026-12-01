# Jail owner recovery

The current macOS path fails `NoLostDiscovery`. A native child can get its owner
mark after the next gateway has checked that owner. The gateway can then delete
the only record that lets a later gateway find the child.

## State and limits

- Three host incarnations, two PIDs, at most two hosts live at once. Host 3 gets
  host 1's PID with a different start time. Hosts 1 and 2 can overlap. Host 1 has
  the old jail provider. Hosts 2 and 3 have a newer reader.
- At most one managed confined child and one socket directory for each of hosts
  1 and 2. Host 3 only sweeps. The child can outlive its host. No handle or session
  is necessary to find a marked child. `Fork`, `ChildReady`, and `InstallMark`
  separate native fork, the ready byte, and Seatbelt setup. `preReady` cannot
  send ready after host death. A child in `forked` has sent ready and can finish
  Seatbelt setup after host death.
- One startup per incarnation. Each startup saves the list of owner records,
  checks each entry once, and can stop between steps. A crash loses the scan
  state, not the owner record. A shutdown sweep does not remove its own record.
  Listing, the liveness read, reading the recorded socket root, and the sweep
  are separate actions. A record can vanish between listing and reading it.
  With a non-default directory, a failed read sends socket cleanup to the
  default root. `LoseStartMetadata` can occur only after a successful start
  time read at claim; it is not assumed to occur on every liveness check.
- `NoLiveOwnerReap`: a startup sweep does not kill a child or remove a socket
  directory of another live owner. `NoLiveOwnerChildKill` isolates the process
  part of that check. `NoSkipOrphanOnReuse`: a replacement with the same
  PID does not cause a stale record with resources to be treated as live.
  `NoLostDiscovery`: a marked child or socket directory always has an owner
  record. This check also applies while the owner lives: the owner can die at
  the next step.
- Safety only. No fairness assumption. A gateway can remain idle and there may
  be no future start. A startup that reads an owner as live does not check it
  again when that owner dies. The model does not promise immediate recovery.

## Code map

Engine paths are relative to `src/com/blockether/vis/internal`. Runtime paths
refer to the `vis-python-runtime` pin `6f482ae`.

| Model action | Code |
| --- | --- |
| Claim and cache owner | `sandbox/jail.clj:240–280`; `gateway/server.clj:2924–2932` |
| List, check liveness, and read the socket root | `sandbox/jail.clj:246–257,294–318` |
| Match the mark, send stop, recheck, and send kill | `sandbox/jail.clj:311–313`; `Jail.java:383–404`; `native/visjail/visjail.c:495–577` |
| Start the helper, list a path, recheck `LIVE`, delete, and return | `SocketDirectory.java:190–229` |
| Record delete returns success or false | `sandbox/jail.clj:311–315` |
| Exit starts a daemon delete; a retry can fail and clear `LIVE` | `Jail.java:210`; `SocketDirectory.java:108–124,136–149` |
| Prepare the socket, fork, then install the mark | `sandbox/jail.clj:688–708`; `Jail.java:201–215,235–240`; `native/visjail/visjail.c:309–324,350–367` |
| Sweep a host at shutdown; keep its record | `gateway/server.clj:3011–3018`; `sandbox/jail.clj:320–327` |
| Use the same identity for the separate live-ports journal | `sandbox/gateway.clj:99–158` |

## Findings

1. **The startup scan can miss a late mark without an I/O fault.** Host 1
   claims its owner, makes a socket directory, and forks. The child makes a
   new session and writes ready, then pauses before `sandbox_init`. Host 1
   dies. Host 2 finds host 1's record, sees that its owner is dead, and runs
   the native scan. The scan does not match the child. The child installs its
   mark. Host 2 sweeps the directory and deletes the record. The child can
   continue with `execvp`; host 3 cannot find the child through that journal.
   This is a leftover **confined** child, not an unconfined launch.
   The ready write and the later `sandbox_init` are separate in
   `native/visjail/visjail.c:309–324,350–367`. The scan only matches a process
   with the owner rule (`:495–505,543–555`). The unlink has no check for a later
   mark (`sandbox/jail.clj:311–315`).
2. **A failed record write does not stop a launch.** Host 1's owner write
   fails. It caches the owner and makes a socket directory with no record.
   It can then launch and die with no record for the next start. `claim-owner!`
   catches `IOException` and still sets `run-owner` (`sandbox/jail.clj:274–280`).
   The spawn uses that return value (`:697–708`).
3. **A socket sweep can lose the record for a directory it leaves.** Host 1
   makes a directory and dies. Host 2 finds its record. The socket sweep returns
   before a delete is confirmed, or the delete fails. Host 2 deletes the owner
   record. `SocketDirectory.sweep` has a bounded wait and can leave a directory
   (`SocketDirectory.java:190–229`). `Jail.endConfined` does not use the socket
   delete count (`Jail.java:383–393`), and the caller deletes the record
   (`sandbox/jail.clj:311–315`). A timeout alone does not prove a permanent
   leak: the helper can still finish. The `{socketTimeout}` trace returns
   before the helper finishes. The `{socket}` trace has a failed delete and no
   pending helper. In both traces, the directory remains at unlink. A failed
   record unlink instead leaves discovery intact (`{unlink}`).
4. **An unavailable start time is treated as death.** This is conditional on
   the OS exposing the start time at claim but not later at the liveness read.
   Host 1 can delete its own record at startup and then launch without one.
   A second host can also classify host 1 as dead and end its marked child
   while host 1 is live. `process-owner` returns nil if `startInstant` is empty;
   `live-owner?` makes that a false liveness result (`sandbox/jail.clj:246–257`).
   Startup does not exclude its own filename (`:305–315`). This check does not
   establish that the OS withholds the start time for this deployment. The
   isolated child check sees `SIGSTOP`, a successful mark recheck, then
   `SIGKILL` of the live owner’s marked child.

The `{rootRead}` profile also finds loss of discovery: `slurp` fails on an
existing stale record → socket cleanup uses `/tmp` instead of the recorded
non-default root → record deletion succeeds. This requires a failed read and
a successful unlink (`sandbox/jail.clj:294–315`).

### Proposed regression cases (not run)

- Late mark: inject a native scan that misses a selected launch which has not
  installed its mark; assert the record survives. Use a native barrier between
  the ready write and Seatbelt setup to validate the real timing.
- Record write: fail the claim write in a temporary home; assert that the
  launch is refused or that it has a discoverable record.
- Socket cleanup: return incomplete cleanup and leave a fixture directory;
  assert the record survives and a later sweep can remove the directory.
- Unknown start time: inject a live handle with an absent start time after
  claim; assert that it causes neither process cleanup nor record removal.

## Results

Everystate, one worker. Failed checks stop at the counterexample, so their state
counts are partial. Run `t.check(path, config=cfg, workers=1)` from
`vis-everystate`. The two tracked configs use all three safety checks. For an
isolated check, replace `Modes` in the default config with the set shown below.

| Config or mode | Result | Distinct / generated | Time (ms) |
| --- | --- | ---: | ---: |
| Default `{splitMark}` | FAIL `NoLostDiscovery` at step 19 | 16,390 / 64,389 | 186.6 |
| Adversarial (all current-code fault modes and `splitMark`) | FAIL `NoLostDiscovery` at step 4 | 28 / 47 | 3.1 |
| `{none}`: mark and fork in one step | PASS, exhaustive | 92,981 / 458,794 | 1219.2 |
| `{splitMark}` without `NoLostDiscovery` | PASS, exhaustive | 204,497 / 1,056,092 | 4359.1 |
| `{write}` | FAIL `NoLostDiscovery` at step 4 | 17 / 29 | 5.4 |
| `{socket}` (persistent delete failure) | FAIL `NoLostDiscovery` at step 16 | 7,474 / 28,630 | 110.1 |
| `{socketTimeout}` (helper still running) | FAIL `NoLostDiscovery` at step 14 | 4,166 / 14,384 | 71.0 |
| `{unlink}` (record may remain) | PASS, exhaustive | 120,385 / 606,851 | 3073.8 |
| `{rootRead}` (non-default root read can fail) | FAIL `NoLostDiscovery` at step 13 | 3,387 / 11,964 | 64.0 |
| `{noStart}` | FAIL `NoLostDiscovery` at step 13 | 4,402 / 14,392 | 69.4 |
| `{noStart}` without `NoLostDiscovery` | FAIL `NoLiveOwnerReap` at step 14 | 7,044 / 23,728 | 97.8 |
| `{noStart}` with `NoLiveOwnerChildKill` only | FAIL `NoLiveOwnerChildKill` at step 15 | 9,753 / 33,949 | 121.3 |
| `{changedMark}` (future compatibility only) | FAIL `NoLostDiscovery` at step 17 | 9,014 / 34,436 | 127.6 |
| `PidOnly` | FAIL `NoSkipOrphanOnReuse` at step 9 | 422 / 1,215 | 11.9 |
| `ReapLiveOwner` | FAIL `NoLiveOwnerReap` at step 13 | 6,494 / 21,609 | 97.8 |
| `DeleteBeforeSweep` | FAIL `NoLostDiscovery` at step 10 | 831 / 2,436 | 18.3 |

Each mutant uses `{none}` to isolate its change. `PidOnly` removes the start-time
comparison. Host 3 reuses host 1's PID and skips host 1's leftover directory.
`ReapLiveOwner` removes the liveness exclusion. Host 2 deletes host 1's socket directory
while host 1 is ready. `DeleteBeforeSweep` removes the wait for sweep
return. Host 2 deletes the record before it removes the leftover directory.

Synthetic model traces cover the other outcomes: a late launch survived the
own sweep; a second host stopped it and died before the kill; a third host
reused the first PID and finished cleanup. A timed-out helper completed after
unlink, a failed record unlink retained the record, and a failed exit callback
cleared `LIVE` so the same host's shutdown sweep could retry. These are model
traces, not operating-system tests.

## Open assumptions

- The two versions share a `VIS_HOME`, owner filename format, Seatbelt owner
  mark and socket root and prefix. The checked pin uses `PID-startEpochMillis`,
  `Seatbelt.ownerService`, and `SocketDirectory.prefix`. The future
  `changedMark` option changes only native mark matching. A new reader then
  leaves a marked old child and deletes its record. This does not claim that
  released versions changed the mark. Cross-version compatibility is not yet
  tested with two binaries.
- Process death, not power loss. A successful record write survives host death.
  No start-time collision. No external file edit or deletion. A healthy scan
  ends the matching child, and a healthy directory sweep completes deletion.
  The native scan has a single target with a stable child PID. It allows
  another sweep or child exit between match and stop. It does not model native
  enumeration errors, signal delivery failures other than process exit,
  descendants created during the native scan, or a child PID changing identity.
  The delete helper has one path. A single retry represents the bounded exit
  delete retry loop. Distinct owner homes are out of scope.
- This model checks the macOS owner sweep. The pinned `Jail.java:395–404` does
  not end owner processes on other platforms. Linux process death and Windows
  job lifetime need their own checks. No native run or Windows probe was done.

**PROPOSAL:** Keep the owner record until cleanup can prove that no marked or
in-progress launch remains and that its socket directories are gone. Treat a
failed claim or unknown liveness as a distinct result; do not treat either as
success. Keep an old-mark cleanup path or refuse incompatible activation.
