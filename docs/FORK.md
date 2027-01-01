# Session forks and runtime state

A fork copies a transcript prefix. The session, session root, turns, iterations and attachments get new IDs. The source stays intact.

## Rules

| Condition | Result |
| --- | --- |
| No turns, or the selected turn is not in the session | HTTP 409 `no-turns` or `unknown-turn`. |
| The selected prefix ends before the first checkpoint | Start with empty runtime state. |
| The selected prefix includes saved state | Copy the saved revisions, remap their turn IDs and set the latest included revision as live. The first worker restores this revision. |
| A pruned revision follows the last available checkpoint in the selected prefix, or a line of the selected state is gone | HTTP 409 `fork-failed`. The fork stays unpublished. |
| The selected turn is still running | Keep the source running. Copy only committed state and save the copy as interrupted, with prior outcome `cancelled` and notice `turn_forked`. |

## Native host

After each block the runtime sends its variables, one line for each. The gateway keeps them in the store: `runtime_checkpoint` has the live state and the latest state of each of the last eight turns with captures, `runtime_checkpoint_line` has the packed lines, a long one in parts of 128 KiB. The states of a session share them, so a block adds only what it changed. This is the same for every runtime. The store records when a turn loses its last checkpoint.

A fork copies the states and their lines in the transaction that copies the transcript. The two sessions share no row. The first worker of a session gets its live state in a fresh runtime with a compatible codec. A damaged line stops that start, not the fork.

Old worker checkpoints do not carry over. The transcript still loads and can be forked. Running a block in a peer session requires its pinned package.

