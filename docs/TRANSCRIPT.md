# Transcript

A transcript is a list of turns. A turn is a list of steps. Live events, attach and reads use one step shape: `step` in `contract/schema/gateway.json`. The gateway owns it. A client replaces steps by id and never infers a state.

## Step

- `id` is `<turn id>:<position>`. A block id is `<step id>:<index>`. Ids never change.
- `status` is `running`, `done`, `failed`, `cancelled` or `interrupted`. Only `running` is open.
- `revision` rises with each change of the step.
- One step of a turn is open at a time. The gateway closes it before the next one opens.
- A closed step has no running block. Its status and revision do not change.

## Events

| Event | Content |
| --- | --- |
| `step.updated` | The whole step, and `previous`: the revision of the step before it |
| `block.updated` | One whole block |
| `step.text` | Text of `thinking` or `assistant_prose` from `offset` (UTF-16) to its end |
| `turn.completed`, `turn.failed`, `turn.cancelled` | `steps`: the revision of every step |

`block.updated` and `step.text` have `base_revision`, the revision that they change. `turn.progress` says what the turn does now. It never changes a step.

They replace `block.preview`, `block.started`, `block.output`, `block.activity`, `content.block.*`, `iteration.*`, `turn.input` and `provider.retry` as sources of transcript data.

Activity in a live `block.updated` can hold only the changed rows and `row_ids`. A client that does not hold `base_revision` reads the step.

## Client rule

1. `step.updated`: replace the held step when the new revision is higher.
2. `block.updated`, `step.text`: skip when `revision` is not higher. Apply when `base_revision` is the held revision. Otherwise read the step.
3. `previous`, `steps` and the attach list: read each step whose revision or status differs. At attach, drop steps that are not in the list, even when the held revision is higher.
4. A read replaces the held step unless a newer event arrived first.

## Attach

`session.attached` has `turn`: `attach_transcript`, or null when no turn runs. It has the start of the turn, the revision of every step, and the open step. An open step that does not fit is absent. The client then reads it.

A client that held a running turn and gets another turn or null reads its own turn once.

## Reads

- `GET /v1/sessions/:sid/turns/:tid/steps` returns `turn_steps`, live or stored. `positions` selects steps. `revisions` always lists every step.
- `GET /v1/sessions/:sid/transcript` returns each turn with `revisions` and `steps`. A window can omit earlier steps from `steps`, never from `revisions`.

## Storage

- The gateway stores a step when it opens, when a block starts or settles, and when it closes. It stores before it sends the event. Text and Activity between these points can be lost in a crash.
- Cancel closes the open block and step as `cancelled`.
- Start-up closes each open block and step as `interrupted`, before a client can attach. A resumed turn opens a new step.
- Migration gives old steps revision 1 and a status from their stored state.

## Check

`contract/fixtures/transcript-steps.json` has the logs, the state after each event and the stored result. The gateway builder and each client reducer test it with lost events, attach at each point and a restart.
