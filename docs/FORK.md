# Session forks and runtime state

The fork route copies the selected transcript prefix to a new session. The
session and its workspace have new IDs. Turns, iterations and attachments get
new IDs. The source session does not change.

## Rules

| Condition | Result |
| --- | --- |
| No turns, or the selected turn is not in the session | HTTP 409 `no-turns` or `unknown-turn`, before the package check. |
| The exact package is missing and no reviewed migration applies | HTTP 409 `runtime-package-unavailable`, with the runtime ID and the required digest in the message. |
| A reviewed migration applies | Migrate the source under its session lock before copying the fork. The new session uses the selected package pin. |
| The selected prefix includes saved state | Copy the sealed revisions, remap their turn IDs and set the latest included revision as live. The first worker restores this revision. |
| A pruned revision follows the last available checkpoint in the selected prefix, or selected state is not valid | HTTP 409 `fork-failed`. Do not publish a fork without its state. |
| The selected turn is still running | Do not stop the source. Save the copy as interrupted, with prior outcome `cancelled` and notice `turn_forked`. Copy only committed state. |

## Native and browser hosts

The native host saves opaque worker state in `runtime-state/<id>.history`.
An atomic catalog points to the live revision and to the revisions for the
last eight transcript turns. Only the store writer changes the catalog or
collects old revisions. A fork checks the seals and links immutable files;
if linking fails, it makes a bounded copy. The store commits the new workspace,
transcript and settings only after the state is ready. A transaction error
removes the staged state. Worker activation uses the existing `vis-runtime/1`
restore and migration operations. It does not clone a running process.

The browser cannot copy state from an ephemeral runtime lease. On the same
route, a selected prefix with executed code returns HTTP 503
`runtime-unavailable`. Text-only prefixes still fork.

Old native state with no turn IDs can supply a whole-session fork, but it
cannot prove a historical prefix. The host refuses such an older cut. A
snapshot from an earlier Vis version can still restore the source; the native
fork route does not copy that old checkpoint store.

## Checks

`session-fork-state` records the fork route after a jailed block. With the locked packages and jail staged through `bin/golden stage`,
run the real worker check:

```sh
tools/e2e/fork-state.py target/release/vis-micro
```

The check starts disposable gateways with a scripted loopback provider. It
compares a historical fork, the latest fork and the parent before and after a
restart, and checks refusals with the pinned package absent.
