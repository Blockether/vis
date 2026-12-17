# Prompt audit

The prompt audit shows every part of the system prompt, who owns it, and how many tokens it costs. You decide what to keep, rewrite, move, or question, and send the changes to the agent.

## When to use

- The prompt grew and you want to see which part costs the most tokens.
- A part belongs to the wrong owner, or to the wrong message.
- You want a second opinion on a prompt part before you change it.

## Open the audit

A developer build of the gateway, one built without a release tag, serves the audit. In the Companion, open **Prompt audit** from the menu of any session. There is no slash command. A release gateway hides the item and answers 404. The audit in the browser needs the web build that the gateway serves: `npm run build:web` writes `apps/vis-companion/dist-web`, while a plain `npm run build` shows the pairing screen. [Install or serve a web build](distributions.md)

The panel lists one variant per runtime, as leader and as subagent.

A variant is `runtime/leader|subagent/interactive|cli`. The runtime of your session as leader comes first. Each variant holds its parts. A part has:

| Field | Meaning |
|---|---|
| `key` | `owner | label`. The key stays with the part when another part moves. |
| `owner` | `vis`, `runtime:<id>`, `extension:<name>`, `project`, `session`, `turn`, `config`, `file`, `custom`. |
| `message` | The system message that holds the part, such as `system-prompt`. |
| `tokens` | Tokens of the part, counted by the provider (`provider`) or estimated (`estimate`). |
| `token_source` | `provider` or `estimate`: which of the two counted the variant. |
| `path` | The file of the part, when there is one. |
| `status` | `new` (no baseline), `changed` (the text differs from the baseline), `same`. |

`removed` lists the keys that the baseline holds and the prompt no longer has.

## The ledger

Each session keeps its own files under its root:

| File | Content |
|---|---|
| `.vis/prompt-audit/<sid>/baseline.json` | The accepted parts of each variant: `at`, `digest`, `tokens`, `note`, `parts`. |
| `.vis/prompt-audit/<sid>/decisions.jsonl` | One decision per line, append-only. A `{"type":"resolve","id":...}` line closes a decision. |

`<sid>` is the audited session’s id. Vis ignores old files without a session id. Each session keeps its auditor’s id in its settings.

A decision holds `id`, `at` (Unix seconds in the file; the API gives Unix milliseconds), `by` (`human` or `agent`), `key`, `variant`, `digest`, `verdict` (`keep`, `rewrite`, `move`, `question`) and `note`. The `digest` is the text the decision is about. When that text changes, the decision is `stale` and the panel says so.

Accept the baseline after a prompt change that you reviewed. Later edits then show as `changed` instead of `new`.

## Send the change requests

`Send to session` queues one turn in the session. The turn lists each open change request with its key, variant, verdict, note, source path, the stale flag and the current text of the part. The agent applies each one in its source and closes it with a note: `done in <sha>`, or `rejected: <why>`. With no open request the call answers 400.

## Talk to the auditor

`Open the auditor` creates a session titled `Prompt audit` once, then returns the same one. It has the root, runtime, provider and model of your session, and its own system prompt holds its role: it reads the audit, records your decisions, and answers short.

Ask it what a part does, whether two parts overlap, or which part to cut. It records a decision only when you say so. The audit does not change prompt text by itself: the agent applies the requests in its turn.

## HTTP

All six calls go under `/v1/sessions/:sid/prompt-audit`. A release gateway answers 404 to each. `/healthz` reports `protocol.dev`.

| Call | Body | Answer |
|---|---|---|
| `GET /v1/sessions/:sid/prompt-audit` | — | `root`, `verdicts`, `variants`, `decisions`, `open`, `auditor` |
| `POST /v1/sessions/:sid/prompt-audit/decisions` | `variant`, `key`, `verdict`, `note` | The decision |
| `POST /v1/sessions/:sid/prompt-audit/decisions/:id/resolve` | `note` | The closed decision, or 404 |
| `POST /v1/sessions/:sid/prompt-audit/accept` | `note` | The variants that it wrote |
| `POST /v1/sessions/:sid/prompt-audit/auditor` | `{}` | `session_id` |
| `POST /v1/sessions/:sid/prompt-audit/send` | `ids`, `note` | `turn_id` |

A runtime or an extension bound to a session reads and writes the audit of its session. The auditor of a session reads and writes that session's audit, and no other, even when two sessions share a root. Anything else answers 403. The gateway sets `by` to `agent` for those calls and to `human` for yours.

An unknown verdict, variant, or key answers 400. The verdicts are `keep`, `rewrite`, `move` and `question`.

## Read one prompt instead

`GET /v1/sessions/:sid/prompt` renders one variant of the prompt with the same owners, digests and text, and leaves the audit alone. It is the call that [project instructions](project-instructions.md#system-prompt-files) describe.
