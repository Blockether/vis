# Session forks and runtime state

A fork copies a transcript prefix. The session, session root, turns, iterations and attachments get new IDs. The source stays intact.

## Rules

| Condition | Result |
| --- | --- |
| No turns, or the selected turn is not in the session | HTTP 409 `no-turns` or `unknown-turn`. |
| The selected prefix ends before the first checkpoint | Start with empty runtime state. |
| The selected prefix includes saved state | Copy the sealed revisions, remap their turn IDs and set the latest included revision as live. The first worker restores this revision. |
| A pruned revision follows the last available checkpoint in the selected prefix, or selected state is not valid | HTTP 409 `fork-failed`. The fork stays unpublished. |
| The selected turn is still running | Keep the source running. Copy only committed state and save the copy as interrupted, with prior outcome `cancelled` and notice `turn_forked`. |

## Native host

Peers write sealed state files in `runtime-state/<id>.peer`. SQLite’s `runtime_checkpoint` table tracks the live revision and the latest revision for each of the last eight turns with captures. The store records when a turn loses its last checkpoint. The fork checks seals and links immutable files, with a bounded copy if linking fails. The store commits the session root, transcript and settings once state is ready. A failed transaction removes staged state. The gateway restores the sealed state into a fresh runtime with a compatible codec.

Old worker checkpoints do not carry over. The transcript still loads and can be forked. Running a block in a peer session requires its pinned package.

## Checks

Stage locked packages and jail with `bin/test-env stage` to test a fork after a jailed block:

```sh
tools/e2e/fork-state.py target/release/vis
```

The test uses disposable gateways and a scripted loopback provider. It compares historical and latest forks with the parent across restart.
