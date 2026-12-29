# Context management

Vis keeps the model's context small by sending only printed output and letting you summarize finished work.

## Folding settled work

After a phase of work, ask Vis for a **fold**.

> Summarize what we learned and what remains open, then continue with the fix.

A fold replaces completed steps in context with conclusions, open questions, files, and test state. `read_session()` reads saved steps without restoring them to context. Wait until a phase is done. Folding every small call can hurt cache reuse.

## Reuse another session's findings

Ask Vis to [consult another session](council.md#ask-vis-to-consult-another-session) and check its findings against the current code. Vis brings back only the findings it needs. The consultation can add to model costs.

## Reuse and refine session helpers

> Find the helper that summarized those rows, update it for the new columns,
> and check its callers.

Add a one-line docstring for `defs()`. Use `doc(name)` for the full text. `apropos` skips helpers.

Redefining a name replaces the saved copy. Check callers, aliases, and captured defaults before redefining it or using `del name`. Existing references keep the old object.

Missing a helper or variable? Check [what survives a restart](python-sandbox.md#sandbox-state-after-a-restart). To reuse a helper outside the session, check its dependencies, preconditions, and tests, then make it an [extension](extending.md). Use [skills](skills.md) for instructions Vis loads on demand.

## How Vis keeps the context small

### One tool, many functions

`py3` can search, read, edit, and test in one block. Only printed output reaches the model. Other results stay in variables. Before each block, Vis refreshes `ctx` with the current scope, budget, and session facts.
Look up paths in `ctx["filesystem"]` and [access by root ID](jail.md) in `ctx["access"]["filesystem"]`.

The model sees short lines, not a copy of the object. For example, `Shell · t1: idle 30s`
means the command has produced no output for at least 30 seconds. `Shell · t1: finished · exit 0`
means it exited successfully. After a fold hides an update, Vis restores missing facts without repeating exit events.
Read `ctx["shells"]` for the current details. Do not parse prompt text as state.

### Discovery instead of catalogs

Vis keeps signatures out of the prompt. `apropos(pattern)` matches public names by case-insensitive regex in manifest order. For guides and skills it also searches titles, leads, headings, and **When to use** items. `doc(name)` reads a tool contract, guide, or skill.

### Read and edit files

The agent reads and edits files. It prints only needed lines, with numbers. `grep` groups numbered matches under `path`. Edits replace exact text that occurs once.

## Reference: folds and context budget

### Fold keys

Pass a string key to `fold_session(key, gist)`.

| Key | Steps |
|---|---|
| `"t2"` | One turn |
| `"t2/i4-i5"` | A range of iterations |
| `"-t3/i9"` | Everything through an iteration |
| `"-t3"` | Every turn through a turn |
| `"t2/i5-"` | Settled steps since an iteration |

Join ranges with commas. Only settled steps can fold. Omit `gist` to drop them from context without a summary. History stays saved. There is no inline undo.

Folding a whole turn removes its request and answer from context, including for chat-only turns. Iteration numbers restart each turn. A range fails if its end is missing, such as `"-t1/i16"` when turn 1 has two iterations. The error lists keys for all past turns.

### Context budget

The leader and each subagent receive fold reminders for their own session. A call to `fold_session` changes the calling agent’s context.

For the exact count and budgets, read `ctx["budget"]` in Python. Programs can use the [Context management API](context-management-api.md).

| Key | Value |
|---|---|
| `input` | Latest input measured by the provider, including context and possibly a rejected overflow request. Excludes live estimates, output usage, and turn totals. |
| `compress_at` | Soft budget |
| `limit` | Hard input limit per request |

Vis reminds the model to fold from 75% of the soft budget. From 90%, it asks for a fold before the next answer. Above 100%, a fold is required while usage stays high.

When work can be folded, the reminder gives a runtime call with a concrete key for settled work. It skips earlier folds so their summaries survive. Supply the facts to keep as the gist.

| Model | Soft budget |
|---|---|
| Claude Opus, Claude Fable, and Claude Sonnet | 250k tokens |
| GPT | 230k tokens |
| Other models or unknown input limit | 200k tokens |

The soft budget is capped at 90% of a known input limit. For GPT with a 204k limit, that's 183,600 tokens.

### Fold measurement

A fold answers with the range that it folded. The numbers come with the next model call: the provider then measures the
whole request again, without an extra call. New output, the summary, and other prompt changes count too.

Read them in `fold_events` of the [usage `health`](context-management-api.md#read-usage-and-cache-health). It lists the folds between the last
two model calls and is absent without one. Folds between the same two calls share one measurement.

| Field | Meaning |
|---|---|
| `fold_kind` | `manual` for `fold_session`. `proactive` for a summary at the soft budget. `emergency` for a summary after the provider refused the input. |
| `outcome` | `applied`, `unchanged`, or `rejected` |
| `before_input_tokens`, `after_input_tokens` | Input that the provider measured before and after the fold. `null` without a measurement. |
| `measured_delta_tokens` | The measured change. Below 0 means less input. Absent without both measurements. |
| `estimated_reduction_tokens` | Estimate of the text that the fold removes. Below 0 when the summary is longer. |
| `estimate_unavailable` | Why there is no estimate |

## Reference: session helpers

```python
print(defs(pattern="summar|count"))
print(defs("summarize_rows"))
print(defs("summarize_rows", details=True))
```

| Call | Result |
|---|---|
| `defs()` | Up to 20 helpers alphabetically, then variables. Each helper shows its first docstring line and a call hint of up to 120 characters. Hints omit annotations and show default types such as `=<int>`. Rows mark restored helpers and unsaved variables. The match count appears only if filtering or paging hides rows. |
| `defs(pattern="summar\|count", limit=10, offset=0)` | Case-sensitive regex on names, first docstring lines, and variable types. `limit` is 1–100. `offset` accepts 0 or more. Increase it to page through matches. |
| `defs("summarize_rows")` | Unchanged source for a helper or the listing row for a variable. Check source for secrets before sharing it. |
| `defs("summarize_rows", details=True)` | Origin, source SHA-256, and up to 20 global or captured names with types and presence. These are hints about dependencies and liveness. Vis skips default and decorator expressions. The hash covers source only. Argument defaults, captured values, and mutable state are outside it. |
