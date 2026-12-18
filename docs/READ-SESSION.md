# read_session

Status: built.

## Decisions

- No events and no log list in `read_session`. Raw gateway events stay in
  `~/.vis/gateway/events/<session>.ndjson` and logs in `~/.vis/logs`; the model
  reads those files directly when it needs them.
- `stdout` is one handle. `chars` is the full length. `read()` reads the whole
  runtime output file under `~/.vis/tool-output` when it is kept, else the text
  in the transcript.
- A shell process belongs to the block that started it: `Block.shells`.
- Routing failures belong to their iteration: `Iteration.routing`.
- `session.read_text` stays hidden. The model knows only `await x.read()`.
- `read_session()` lists turns without blocks. Blocks come with `turn=N`, or with
  `from_turn` and `to_turn` for at most 10 turns. Measured on a 46-turn session
  with 3574 iterations: the full index took 0.6 to 1.8 s and 3 MB, almost all of
  it block handles that no one printed.
- Handle refs are short and hold no session id; the reply names the session.
- No schema change. Turn rows carry counts from one SQL query that does not
  unpack `tool_calls`; blocks come from a narrow read of a few columns.
- The prompt guide `history` and the `read_session` binding description both
  name `await x.read()`. A model that does not know it would print handles and
  stop.

One tool reads a session: `read_session`. It returns an index. Long texts
come as handles that Python reads on demand. Printing the result shows a
short index; the object itself holds every field for Python to walk.

## Rules

1. Session history has one implementation, in `vis-gateway-core/src/history.rs`.
   The HTTP route `/inspect` and its views go away. In their place,
   `GET /v1/sessions/:sid/history?turn=&from_turn=&to_turn=&search=` returns the
   same index, and `GET /v1/sessions/:sid/history/text?ref=&from=` reads a handle.
   The SDK has `Session.history(...)` with the same objects; `text.read()` is
   sync in the sync client and awaited in `aio`.
2. `read_session` sends metadata and handles, never a long text.
3. A handle reads its full text with `await handle.read()`. The model never
   sees an offset, a limit or a slice.
4. `print` shows a short index. Fields, iteration and `json.dumps` see the
   whole value (the `Printed` pattern in `session_display.py`).
5. A shell log belongs to the block that started it, a routing failure to its
   iteration. There is no separate log list.
6. No compatibility. Old arguments fail with a message that names the new call.

## Model API

```python
s = await read_session()                          # this session, every turn, no blocks
s = await read_session(id)                        # another session: UUID, prefix or vis_session_id#
s = await read_session(turn=3)                    # one turn with its blocks
s = await read_session(from_turn=10, to_turn=19)  # a range, both ends included; blocks up to 10 turns
m = await read_session(search="sccache tmp")      # matches; works with id and a range
```

- Arguments: `id`, `turn`, `from_turn`, `to_turn`, `search`. Nothing else.
- `turn` together with `from_turn` or `to_turn` is an error.
- A turn out of range is an error that names the turn count.
- `view`, `iteration`, `block`, `offset`, `limit`, `text_offset` and `log` fail with
  `read_session takes id, turn, from_turn, to_turn and search.`

## Data model

```text
Session
  id, title, channel, model, created_at, turn_count, usage
  turns: [Turn]                    # the selected turns only

Turn
  position, status, duration_ms, usage
  iteration_count, block_count, failed_block_count
  request: Text                    # a Council turn also has author
  answer:  Text | None
  error:   Text | None             # why the turn failed
  iterations: [Iteration]          # only with turn=N or a range of at most 10 turns

Iteration
  position, status, model, duration_ms
  blocks: [Block]
  routing: [Routing]               # failures only; empty when the model answered first time

Block
  position, duration_ms
  code:   Text
  stdout: Text | None              # the whole runtime output when it is kept
  error:  Text | None
  shells: [Shell]                  # processes this block started

Shell
  name                             # the alias, such as bash-1
  state: "exited" | "stopped" | "timed_out" | "failed" | None   # None: still running or unknown
  exit:  int | None
  output: Text                     # the whole process log

Routing
  kind                             # provider-retry, provider-fallback or model-fallback
  from_model, to_model, reason, error

Text                               # a handle
  chars                            # length in characters
  preview                          # first 160 characters
  await text.read() -> str         # the full text
```

`usage` is the token and cost total, `{input_tokens, output_tokens,
cache_read_tokens, cost}`, on each turn. The session's `usage` is the sum of its
turns: what this session's own model calls cost. Subagents and extensions that
the session started are not in it.

Without blocks, a turn is a few hundred bytes. With blocks, everything except
the content of a `Text` still arrives in the first reply: about 100 to 200 bytes
per block. Reading `iterations` on a turn without blocks raises
`This index has no blocks. Use read_session(turn=N).`

```python
s = await read_session()
bad = [t.position for t in s.turns if t.failed_block_count]
t = (await read_session(turn=bad[-1])).turns[0]
answer = await t.answer.read()
failed = [b for i in t.iterations for b in i.blocks if b.error]
tail = (await failed[0].stdout.read())[-2000:]
log = await failed[0].shells[0].output.read()
fallbacks = [r for i in t.iterations for r in i.routing]
```

## How a handle reads

A `Text` holds `ref`, a short address within its session:
`t:<turn>:<part>` (request, answer, error), `b:<turn>:<iteration>:<block>:<part>`
(code, stdout, error), `l:<log name>` or `r:<token>` (a reply too large for one
tool result, kept for ten minutes). The reply names its session once
(`session.id`, or `session_id` for search), and each handle keeps it.

`read()` calls the binding `session.read_text(ref, from, session_id)`. The model does not call that
binding itself, and `apropos` does not list it. It exists only so that `Text.read()`
can work. A model-facing `read_text(ref)` would bring offsets back.

A text over `tool_result_bytes` (1 MiB on the wire) is read in parts: the gateway
answers with one part and the address of the next, and `read()` joins them.
The parts are internal; the caller gets one `str`. The wire limit stays as it is.

Over HTTP, `/v1/sessions/:sid/history/text?ref=&from=` reads the same refs; the
path names the session.

A text of at most 160 characters is whole in `preview`, and `read()` returns it
with no call. A handle is plain data, so it survives a checkpoint.

## Logs on blocks and iterations

- Runtime output: `store/tool_output.rs` names the kept file
  `turn-<turn>-step-<iteration>-form-<block>-<id>.log`. The block's `stdout`
  handle points at it.
- Shell: the lease id of a block is `turn-<turn>-step-<iteration>-form-<block>-<n>`
  (`vis-tools/src/native/session.rs`). `sdk_shell.rs` names the process log
  `turn-…-form-<block>-<alias>.log`, so the log finds its block. When the process
  ends, `processes.rs` writes `<log>.exit` with `state` and `exit`.
- Routing: each line of `logs/<date>/routing/<session>.jsonl` has `turn_id` and
  `iteration_id` (`vis-store/src/logs.rs`, `RoutingLine`). Its
  `llm.routing/*` events become `Iteration.routing`.
- A background process stays on the block that started it.
- An expired log file (`tool-output` retention) is left out.

## Prompt

The guide `history` in `vis-python-runtime/package/session/vis-runtime.json`
and the binding description say how to read. The guide is:

```text
History: `s = await read_session()` lists turns: status, counts, request, answer and error. `turn=N`, or `from_turn=A, to_turn=B` up to 10 turns, adds s.turns[i].iterations[j].blocks[k]. `id` reads another session, `search="words"` gives matches. code, stdout, error, answer and request are handles: `await x.read()` gives the whole text. A block's shells[n].output is its process log; iteration.routing lists model fallbacks. Raw events and logs: ~/.vis/gateway/events, ~/.vis/logs.
```

## search

```text
Matches (a list)
  words, matched_words, turns_scanned, count
  [Match]
    turn, iteration?, block?, part     # part: request, answer, code, stdout or error
    line                               # line number in the source text
    text                               # the matching line, at most 300 characters
    source: Text                       # handle to the whole source text
```

```python
m = await read_session(search="SUN_LEN")
whole = await m[0].source.read()
```

The gateway reads every match and returns them all as small rows. There is no
limit and no next offset. A session of more than 10 000 turns needs a range:
`Pass from_turn and to_turn to search a session this large.`

## What print shows

```text
>>> print(await read_session())
session 13c8f949 "Fix /tmp grant" · tui · glm-5.3 · 7 turns · 1.2M tok · $3.41
t1 done      21 it  19 b      "Fix the /tmp grant for py3…"  → "Pushed 042e58f8b…"
t3 error      3 it   2 b 1 ✗  "Release vis-lang-python"      ✗ "uv: not found"
…
t7 running    4 it   3 b      "Show the read_session interface…"
Blocks: read_session(turn=N). Read a text: await s.turns[i].answer.read()

>>> print(await read_session(turn=3))
t3 error · 3 it · 41 s · "Release vis-lang-python"
 i1 glm-5.3  b1 ok     print(await show(...))       stdout 1.2k
             b2 ok     r = await bash("cargo …")    stdout 48k
 i2 glm-5.3  ⚠ provider-fallback glm-5.3 → kimi-k2 rate-limit 429
             b1 error  await bash("uv pip …")       ✗ FileNotFoundError: uv  $ bash-1 → 127
answer 812 chars
```

- At most 20 lines. A longer session shows its first and last turns and
  `… 140 turns: s.turns` between them.
- A line holds at most 200 characters.
- `print(text)` shows `preview` and `chars`; only `read()` gives the content.
- The clip marker in the transcript (`tool_output::inline`) stays as it is.
  The model finds the full text through the index.

## Where the code goes

```mermaid
flowchart LR
  PY["py3: read_session, Text.read()"] --> CB["vis-gateway-server<br/>host/callbacks/history.rs<br/>arguments only"]
  CB --> H["vis-gateway-core/src/history.rs<br/>index, search, read_text"]
  H --> ST["store: metadata with text lengths,<br/>one text by address"]
  H --> LG["logs: routing by iteration_id,<br/>shell and runtime files by block"]
```

| Place | Change |
|---|---|
| `vis-gateway-core/src/routes/transcripts/inspect.rs` | Deleted. `routes/transcripts/history.rs` serves `/history`, `/history/text` and `trajectory.json`. |
| `vis-gateway-core/src/history.rs` (new) | `Session`, `Turn`, `Iteration`, `Block`, `Shell`, `Routing`, text handles; `index`, `search`, `read_text`. |
| `vis-store`, `vis-store-sqlite` | `turns_block_counts`: block and failed-block counts per turn, one SQL query, no `tool_calls` unpacking. `turns_history_steps`: a narrow read of position, status, duration, model, code and `tool_calls`. No schema change. |
| `vis-gateway-server/src/store/transcript.rs` | `history(sid, offset, limit, steps)`: turn rows with counts, and steps only when asked. |
| `vis-gateway-server/src/host/callbacks/history.rs` | Arguments `id, turn, from_turn, to_turn, search`; binding `session.read_text`. Delete `window`, `slice`, limit halving and `text_offset`. |
| `vis-gateway-server/src/host/runtime/sdk_shell.rs` | Name the process log by the block's lease id. `processes.rs` writes `<log>.exit`. |
| `vis-gateway-server/src/session_logs.rs` | Routing failures by iteration; runtime and shell files by block. |
| `vis-python-runtime/resources/vis-python/session_history.py` | `Session`, `Turn`, `Iteration`, `Block`, `Text`, `Matches`: dot access, `read()`, renderers. |
| `contract/schema/gateway.json`, `sdk.json`, `runtime-session.json`, fixtures | Drop `/inspect`; add the reply shape and `read_text`; run `cargo run --bin vis-gen`. |
| SDK `_entities/history.py`, `_entities/session.py`, `_routes.py`, generated types | `Session.history`; private op `Session._history_text` reads a handle. |
| guide `history` in `vis-python-runtime/package/session/vis-runtime.json` | The calls, when blocks come, `await x.read()`, `search`. |

## What goes away without a replacement

The views `diagnosis`, `events`, `full`, `council` and `usage` go away.

- Usage stays as the `usage` field on `Session` and `Turn`.
- Council input stays on `Turn.request`, with the author.
- Errors stay on `Block.error`, so `diagnosis` is a list comprehension.
- Raw events stay in `~/.vis/gateway/events/<session>.ndjson`.

## Tests

1. A session with 7 MB of stdout: the index is under 64 KiB, and its print is at
   most 20 lines and about 4 KiB. `read_session()` has no blocks; `turn=N` has them.
2. `await block.stdout.read()` returns all 7 MB through a real Python runtime,
   over the 1 MiB wire limit.
3. Emoji and other multi-byte characters survive, also at a part boundary.
4. Ranges: `turn`; `from_turn` and `to_turn`; a turn out of range; `turn` with a
   range; old arguments fail with the new call.
5. `search`: coordinates are right, and `source.read()` holds the matching line.
6. Routing failures go to their iteration; a shell log goes to the block that
   started it, with its exit; the runtime file backs `stdout`.
7. Another turn's logs stay out.
8. A `Text` handle still reads after a checkpoint and restore.
9. `/inspect` answers 404.
10. The prompt guide names `await x.read()`.
