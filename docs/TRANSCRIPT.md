# Transcript

A transcript is a list of turns. A turn is a list of steps. Live events, attach and reads use one step shape: `step` in `contract/schema/gateway.json`. The gateway owns it. A client replaces steps by id and never infers a state.

## Step

- `id` is `<turn id>:<position>`. A block id is `<step id>:<index>`. Ids never change.
- `status` is `running`, `done`, `failed`, `cancelled` or `interrupted`. Only `running` is open.
- `revision` rises with each change of the step.
- One step of a turn is open at a time. The gateway closes it before the next one opens.
- A closed step has no running block. Its status and revision do not change.
- A `cancelled` or `interrupted` block with neither `started_at` nor `duration_ms` never ran. A client shows it as not run, without a timer.
- When a batch ends early, each call of the reply that did not start stays as a block with its `code`, `display_language` and `tool_call_id`. It is `interrupted` after a gateway stop, else `cancelled`: after a cancel, a fatal result, a repeated failure or a reply that the output limit cut. The step of a cut reply is `failed`.
- The partial calls of a reply that is sent again go away.

## Events

| Event | Content |
| --- | --- |
| `step.updated` | The whole step, and `previous`: the revision of the step before it |
| `block.updated` | One whole block |
| `step.text` | Text of `thinking` or `assistant_prose` from `offset` (UTF-16) to its end |
| `turn.completed`, `turn.failed`, `turn.cancelled`, `turn.interrupted` | `steps`: the revision of every step |

`turn.cancelled` means that a person stopped the turn, or a leader stopped its subagent. `turn.interrupted` means that the gateway stopped before the turn ended; `error` has the reason. A turn that resumes after a restart is not interrupted.

`block.updated` and `step.text` have `base_revision`, the revision that they change. `turn.progress` says what the turn does now. It never changes a step. A provider retry is `progress: "provider-retry"` with `attempt`, `max_retries`, `delay_ms` and `error`, after a `step.updated` with the cleared text. An `event.elided` frame for a step has `turn_id` and `step_id`; the client reads that step.

They replace `block.preview`, `block.started`, `block.output`, `block.activity`, `content.block.*`, `iteration.*`, `turn.input` and `provider.retry` as sources of transcript data.

Activity in a live `block.updated` can hold only the rows that changed since `base_revision`. The event then has `row_ids`: every row id, in order. The client takes the other rows from the held block, and reads the step when one is missing. Without `row_ids` the rows are complete. A stored step and a read never have `row_ids`.

## Client rule

1. `step.updated`: replace the held step when the new revision is higher.
2. `block.updated`, `step.text`: skip when `revision` is not higher. Apply when `base_revision` is the held revision. Otherwise read the step.
3. `previous`, `steps` and the attach list: read each step whose revision or status differs. At attach, drop steps that are not in the list, even when the held revision is higher.
4. A read replaces the held step unless a newer event arrived first.

## Attach

`session.attached` has `turn`: `attach_transcript`, or null when no turn runs. It has the start of the turn, the revision of every step, and the open step. An open step that does not fit is absent. The client then reads it.

`is_start_truncated: true` means that the gateway cut text from `start` to fit `max_seed_bytes`. The client keeps the full request that it holds, or reads the turn. It never replaces a full text with a cut one.

A client that held a running turn and gets another turn or null reads its own turn once.

## Reads

- `GET /v1/sessions/:sid/turns/:tid/steps` returns `turn_steps`, live or stored. `positions` selects steps. `revisions` always lists every step.
- `GET /v1/sessions/:sid/transcript` returns each turn with `revisions` and `steps`. A window can omit earlier steps from `steps`, never from `revisions`.

## Storage

- The gateway stores a step when it opens, when a block starts or settles, and when it closes. It stores before it sends the event. Text and Activity between these points can be lost in a crash.
- Cancel closes the open block and step as `cancelled`.
- Start-up closes each open block and step as `interrupted`, before a client can attach. A resumed turn opens a new step. Any other open turn ends as `interrupted`.
- The stored open step also has the calls that wait to run. Reads leave them out until the step closes.
- Migration gives old steps revision 1 and a status from their stored state.

## Check

`contract/fixtures/transcript-steps.json` has the logs, the state after each event and the stored result. The gateway builder and each client reducer test it with lost events, attach at each point and a restart.
