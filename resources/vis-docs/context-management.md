# Context management

A long session fills the model's context window with old file reads and tool output. Vis sends only
what the agent prints and can replace completed steps with a summary. The full history stays saved.

## When to use

- **A long session spends tokens on old file reads and tool output.** Ask Vis to
  [fold the settled work](#folding-settled-work) into a summary before the next phase.
- **Another session already investigated your problem.**
  [Reuse its findings](#reuse-another-session-s-findings).
- **You need a helper that Vis wrote earlier, with changes.** Ask Vis to
  [find and refine it](#reuse-and-refine-session-helpers).
- **You want to know why Vis prints only part of a result, or how it edits files.** Read
  [One tool, many functions](#one-tool-many-functions) and
  [Read and edit files](#read-and-edit-files).
- **Your own program must show the context budget, the usage, or the cost of a session.** Use the
  [Context management API](context-management-api.md).

## Folding settled work

When you finish a phase of research, ask Vis to summarize it:

> Summarize what we learned and what remains open, then continue with the fix.

Vis calls that summary a **fold**. It replaces completed steps in the model's context with
conclusions, open questions, relevant files, and test state. With session introspection on, you can
inspect the saved steps. Calling `read_session()` does not put those steps back into the conversation.

Fold when a completed phase makes room for substantial new work. Vis sends the model a `hint` as
the session nears its context budget. Folding after every small tool call can reduce prompt-cache reuse.

## Reuse another session's findings

Ask Vis to [consult the other session](council.md#ask-vis-to-consult-another-session). Vis brings
back the findings it needs, not the transcript, and checks them against the current code. A
consultation can incur model charges without reducing your total cost.

## Reuse and refine session helpers

Ask Vis to adapt a helper it already wrote:

> Find the helper that summarized those rows, update it for the new columns,
> and check its callers.

A one-line docstring helps `defs()` find a helper. `doc(name)` returns the full docstring. Helpers
do not appear in `apropos`. See [what Vis saves and restores](python-sandbox.md#sandbox-state-after-a-restart)
if a helper or variable disappears.

Redefining a name replaces the saved copy, but Python does not update existing references. Check
aliases, captured defaults, and callers before you redefine a name or remove it with `del name`.

To reuse a helper outside the session, ask Vis to make it an [extension](extending.md). Review
its dependencies, preconditions, and tests first.

## How Vis keeps the context small

### One tool, many functions

With `py3`, the model can search, read, edit, and test in one Python block. Only printed output
reaches the model. The other results stay in variables. Before each block, Vis rebuilds `session`
with the latest turn, filesystem roots, budget, and extension context.

### Discovery instead of catalogs

Vis leaves function signatures out of the prompt. `apropos(pattern)` searches public symbol
names with a case-insensitive regular expression and returns matches in manifest order. For guides
and skills it also searches titles, openings, headings, and `When to use` items. The agent calls
`doc(name)` to read a tool contract, guide, or skill.

### Read and edit files

The agent reads and writes files in Python. It prints only the lines it needs, with line numbers.
`grep` groups numbered matches under a `path` header. An edit replaces exact text only if that
text occurs once.

## Reference: folds and context budget

### Fold keys

`fold_session(key, gist)` replaces settled steps with your summary. A string key selects them:

| Key | Steps |
|---|---|
| `"t2"` | One turn |
| `"t2/i4-i5"` | A range of iterations |
| `"-t3/i9"` | Everything through an iteration |
| `"-t3"` | Every turn through a turn |
| `"t2/i5-"` | The settled steps since an iteration |

The agent can join separate ranges with commas, but cannot fold the live step. If the agent
omits `gist`, Vis removes the steps from context without a summary. The history stays saved,
but there is no inline undo.

If the agent selects an entire earlier turn, the fold also removes that turn's request and answer
from context. Chat turns without tool calls work the same way.

Iteration numbers start over each turn. `fold_session` rejects a range that ends at a missing
iteration. For example, `"-t1/i16"` fails if turn 1 has only two iterations. The error lists the
keys for all earlier turns.

### Context budget

`session["utilization"]` reports these values:

| Key | Value |
|---|---|
| `latest_measured_input_tokens` | The latest request input that the provider measured, context included. It can include a rejected overflow request. It is not a live count, output usage, or a turn total |
| `auto_compress_above` | The soft budget |
| `model_input_limit` | The hard input limit for each request |
| `hint` | A request to fold. It is absent below 75% of the soft budget |

Python's `session` keeps the exact `latest_measured_input_tokens`. In the model's context, Vis
rounds the count in steps of one twentieth of the soft budget, with a minimum step of 1,000 tokens.
Vis sends a new count only when the input changes by a step.

At or above 90% of the soft budget, `hint` asks for a fold before the next answer. Above 100%, Vis
requires a fold while the count stays high. If earlier turns remain after the initial run of
folded turns, the hint supplies a key that covers all remaining earlier turns. A fold that covers
an earlier fold replaces its gist.

| Model | Soft budget |
|---|---|
| Claude Opus, Claude Fable, and Claude Sonnet | 250k tokens |
| GPT | 230k tokens |
| Other models, or an unknown input limit | 200k tokens |

The soft budget is never more than 90% of a known input limit. For example, a 204k input limit
gives a GPT model a budget of 183,600 tokens.

### Fold measurement

Vis estimates how much text the fold removed and includes that local estimate in the receipt.
The next provider response measures the change for the whole request without an extra call. New
tool output, the summary, and other prompt changes also count, so the change can differ from the
fold estimate.

Request health stores `fold_measurement` with `status: "measured"`, `before_input_tokens`,
`after_input_tokens`, and `net_reduction_tokens`. Positive `net_reduction_tokens` means less input.
Negative means more. Folds between the same two requests share one measurement and `fold_count`.

The status is `pending` until the response arrives. If usage is missing or the turn changes,
Vis sets `unavailable` and gives a `reason`. An unknown or changed provider or model has the same
result. See [context diagnostics](context-management-api.md) for what programs can read. The model
does not get these details in each request.

## Reference: session helpers

To find or inspect `summarize_rows`, use `defs()`:

```python
print(defs(pattern="summar|count"))
print(defs("summarize_rows"))
print(defs("summarize_rows", details=True))
```

- `defs()` lists up to 20 helpers alphabetically with their call hints and first docstring lines.
  A call hint has at most 120 characters and omits annotations. It shows a default's type, for
  example `=<int>`, not its value. Rows mark restored helpers and unsaved variables.
  Variable rows follow the helpers. [Sandbox state](python-sandbox.md#sandbox-state-after-a-restart)
  explains those rows.
- The match count appears only if a pattern or page hides rows.
- `defs(pattern="summar|count", limit=10, offset=0)` matches names, first docstring lines, and
  variable types with a case-sensitive regex. `limit` accepts 1 to 100. `offset` accepts zero or
  more. Increase the offset for another page or narrow the pattern to filter the results.
- `defs("summarize_rows")` returns the unchanged source. For a variable, it returns the listing row.
  Check source for secrets before you share it.
- `defs("summarize_rows", details=True)` returns the origin, the source SHA-256, and up to 20 global
  or captured names with their types and presence. These hints do not prove dependencies or liveness.
  Vis does not inspect default or decorator expressions. The hash identifies the source, not
  argument defaults, captured values, or mutable state.

## See also

- To read context, usage, and cache health from your program, use the [Context management API](context-management-api.md).
- To check which Python state survives a restart, read [Python sandbox](python-sandbox.md).
- To turn a repeated helper into a tool, read [Extending Vis](extending.md).
- To write instructions that Vis loads on demand, read [Skills](skills.md).
