# read_session

Status: approved. Being built.

## Decisions

- Events are a field, not a view: `Session.events` and `Turn.events`, read with
  `await x.read()`.
- `session.read_text` stays hidden. The model knows only `await x.read()`.
- The prompt guide `history` and the `read_session` binding description both
  name `await x.read()`. A model that does not know it would print handles and
  stop.

One tool reads a session: `read_session`. It returns an index. Long texts and
logs come as handles that Python reads on demand. Printing the result shows a
short index; the object itself holds every field for Python to walk.

## Rules

1. Session history has one implementation, in `vis-gateway-core/src/history.rs`.
   The HTTP route `/inspect` and its views go away.
2. `read_session` sends metadata and handles, never a long text.
3. A handle reads its full text with `await handle.read()`. The model never
   sees an offset, a limit or a slice.
4. `print` shows a short index. Fields, iteration and `json.dumps` see the
   whole value (the `Printed` pattern in `session_display.py`).
5. Logs belong to the iteration that made them. There is no separate log tool.
6. No compatibility. Old arguments fail with a message that names the new call.

## Model API

```python
s = await read_session()                          # this session, every turn
s = await read_session(id)                        # another session: UUID, prefix or vis_session_id#
s = await read_session(turn=3)                    # one turn
s = await read_session(from_turn=10, to_turn=20)  # a range, both ends included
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
  events: Events                   # the gateway event journal of the session

Turn
  position, id, status, duration_ms, usage
  request: Text                    # a Council turn also has author
  answer:  Text | None
  iterations: [Iteration]
  events: Events                   # journal rows with this turn_id

Iteration
  position, id, status, model, duration_ms
  blocks: [Block]
  logs:   [Log]                    # routing of this iteration, and the processes it started

Block
  position, id, duration_ms
  code:   Text
  stdout: Text | None
  error:  Text | None

Log
  kind: "routing" | "shell" | "runtime"
  name, bytes, lines
  block: int | None                # the block that started the process
  text: Text

Events                             # a handle
  await events.read() -> [Event]   # rows in seq order

Event
  type, seq, ts, turn_id?, fields  # fields: the rest of the journal row

Text                               # a handle
  chars                            # length in characters
  preview                          # first 160 characters
  await text.read() -> str         # the full text
```

`usage` is the token and cost total, `{input_tokens, output_tokens,
cache_read_tokens, cost}`, on the session and on each turn.

Everything except the content of a `Text` arrives in the first reply: about
100 to 200 bytes per block.

```python
s = await read_session()
t = s.turns[-1]
answer = await t.answer.read()
failed = [b for i in t.iterations for b in i.blocks if b.error]
tail = (await failed[0].stdout.read())[-2000:]
trace = await t.iterations[0].logs[0].text.read()
```

## How a handle reads

A `Text` holds `ref`, an opaque address from the gateway:
`(session, turn_id, iteration_id, block, part)` or a log file.

`read()` calls the binding `session.read_text(ref)`. The model does not call that
binding itself, and `apropos` does not list it. It exists only so that `Text.read()`
can work. A model-facing `read_text(ref)` would bring offsets back.

A text over `tool_result_bytes` (1 MiB on the wire) is read in parts: the gateway
answers with one part and the address of the next, and `read()` joins them.
The parts are internal; the caller gets one `str`. The wire limit stays as it is.

A text of at most 160 characters is whole in `preview`, and `read()` returns it
with no call. A handle is plain data, so it survives a checkpoint.

## Events

The gateway keeps one event journal per session (`vis-events`, `FileJournal`).
A row has `type`, `seq`, `ts`, `session_id` and, for turn events, `turn_id`.
`Session.events` reads every retained row; `Turn.events` reads the rows of that
turn. The journal is bounded (`MAX_JOURNAL_BYTES`, 16 MiB) and drops old rows,
so `read()` returns what is retained. `Events.first_seq` names the oldest
retained row; `Events.complete` is false when rows before it are gone.

`read()` uses the same internal binding as `Text.read()`, with an events
address, and the same parts on the wire.

## Logs on iterations

- Routing: each line of `logs/<date>/routing/<session>.jsonl` has `turn_id`
  and `iteration_id` (`vis-store/src/logs.rs`, `RoutingLine`). The iteration
  gets its lines.
- Shell and runtime: today a process log file is named only by session and alias
  (`host/runtime/sdk_shell.rs`, `log_files`). The process has `Caller.call`,
  the `CallId` of the block that started it. Change: when a process starts, store
  a row `(session, block call id, log path, kind, started_at)`. `history.rs`
  maps the block to its iteration and lists the file under that iteration with
  `block` set.
- A background process that lives across several iterations belongs to the
  iteration that started it.
- An expired log file (`tool-output` retention) is left out of the list.

## Prompt

The guide `history` in `vis-python-runtime/package/session/vis-runtime.json`
and the binding description say how to read. The guide is:

```text
History: `s = await read_session()` prints an index of turns; `turn=N` or
`from_turn=A, to_turn=B` selects, `id` reads another session, `search="words"`
gives matches. Walk it in Python: s.turns[i].iterations[j].blocks[k].
code, stdout, error, answer and request are handles: `await x.read()` gives the
whole text. Logs: iteration.logs[n].text. Events: s.events or turn.events,
`await x.read()`.
```

## search

```text
Matches (a list)
  words, matched_words, turns_scanned, count
  [Match]
    turn, iteration?, block?, part     # part: request, answer, code, stdout, error or log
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
t1 done    21 it  "Fix the /tmp grant for py3…"   → "Pushed 042e58f8b…"
t3 error    3 it  "Release vis-lang-python"       ✗ "uv: not found"
…
t7 running  4 it  "Show the read_session interface…"
Read a text: await s.turns[i].iterations[j].blocks[k].stdout.read()

>>> print(await read_session(turn=3))
t3 error · 3 it · 41 s · "Release vis-lang-python"
 i1 glm-5.3  b1 ok     print(await show(...))       stdout 1.2k
             b2 ok     r = await bash("cargo …")    stdout 48k
             logs: routing 2 lines
 i2 glm-5.3  b1 error  await bash("uv pip …")       ✗ FileNotFoundError: uv
             logs: routing 3 lines · shell uv-1a2b.log 4 kB (b1)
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
  H --> LG["logs: routing by iteration_id,<br/>process logs by block call id"]
```

| Place | Change |
|---|---|
| `vis-gateway-core/src/routes/transcripts/inspect.rs` | Delete: `/inspect`, views, `selectors`, `block_cursor`, `page_iterations`, `select_blocks`, `detail`, search paging. |
| `vis-gateway-core/src/history.rs` (new) | Typed `Session`, `Turn`, `Iteration`, `Block`, `Log`, `TextRef`; `index`, `search`, `read_text`. |
| `vis-store`, `vis-store-sqlite` | Read metadata with text lengths and no content; read one text by address. Today `transcript()` loads whole turns with stdout. Table for process logs by block. |
| `vis-gateway-server/src/host/callbacks/history.rs` | Arguments `id, turn, from_turn, to_turn, search`; binding `session.read_text`. Delete `window`, `slice`, limit halving and `text_offset`. |
| `vis-gateway-server/src/host/runtime/sdk_shell.rs` | On process start, record `Caller.call`, log path and kind. |
| `vis-gateway-server/src/session_logs.rs` | Give the logs of one iteration instead of a file list with offsets. |
| `vis-python-runtime/resources/vis-python/session_display.py` | `Session`, `Turn`, `Iteration`, `Block`, `Log`, `Text`, `Matches`: dot access, `read()`, renderers. |
| `contract/schema/gateway.json`, `sdk.json`, `runtime-session.json`, fixtures | Drop `/inspect`; add the reply shape and `read_text`; run `cargo run --bin vis-gen`. |
| SDK `_outside.py`, `_host_protocol.py`, generated types | New signatures. |
| `apps/vis-tui/crates/vis-tui/tests/ui/media.rs` | Drop the `/inspect` use. |
| guide `history` in `vis-python-runtime/package/session/vis-runtime.json` | Three lines: the calls, `await x.read()`, `search`. |

## What goes away without a replacement

The views `diagnosis`, `events`, `full`, `council` and `usage` go away.

- Usage stays as the `usage` field on `Session` and `Turn`.
- Council input stays on `Turn.request`, with the author.
- Errors stay on `Block.error`, so `diagnosis` is a list comprehension.
- The event journal is `Session.events` and `Turn.events`.

## Tests

1. A session with 7 MB of stdout: the index is under 64 KiB, and its print is at
   most 20 lines and about 4 KiB.
2. `await block.stdout.read()` returns all 7 MB through a real Python runtime,
   over the 1 MiB wire limit.
3. Emoji and other multi-byte characters survive, also at a part boundary.
4. Ranges: `turn`; `from_turn` and `to_turn`; a turn out of range; `turn` with a
   range; old arguments fail with the new call.
5. `search`: coordinates are right, and `source.read()` holds the matching line.
6. Events: `Turn.events.read()` gives only that turn's rows; a rotated
   journal sets `complete` to false.
7. Logs: routing lines go to their iteration; a shell log goes to the block and
   iteration that started it; a background shell stays on its first iteration.
8. A `Text` handle still reads after a checkpoint and restore.
9. `/inspect` answers 404.
10. The prompt guide names `await x.read()`.
